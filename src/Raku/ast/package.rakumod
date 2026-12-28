#-------------------------------------------------------------------------------
# Base class for all package related objects, and for the -package- statement
# itself

class RakuAST::Package
  is RakuAST::Term
  does RakuAST::Declaration
  does RakuAST::LexicalScope
  does RakuAST::PackageInstaller
  does RakuAST::Lookup
  does RakuAST::StubbyMeta
  does RakuAST::TraitTarget
  does RakuAST::ImplicitBlockSemanticsProvider
  does RakuAST::Doc::DeclaratorTarget
  does RakuAST::ParseTime
  does RakuAST::BeginTime
  does RakuAST::IMPL::ImmediateBlockUser
  does RakuAST::AttachTarget
{
    has RakuAST::Name $.name;
    has RakuAST::Code $.body;
    has Mu            $!attribute-type;
    has Mu            $!how;
    has Mu            $!declarator-how;
    has Str           $.repr;
    has Bool          $.augmented;
    has str           $!parsed-declarator;

    has Mu   $!block-semantics-applied;
    has Bool $.is-stub;
    has Bool $!stub-defused;
    has Bool $.is-require-stub;
    has Bool $!installed;

    has Mu $!compose-exception;

    # A hand built role makes its type at construction, before it has a
    # resolver. PERFORM-PARSE sets the colonpairs it could not evaluate then.
    has Mu $!pending-colonpairs;

    # MOP-generated accessor QAST, captured from a transient
    # CompilerServices in PRODUCE-META-OBJECT and spliced into the
    # package body by IMPL-EXPR-QAST. Holding the QAST rather than the
    # CompilerServices keeps Resolver/QASTContext off the AST.
    has QAST::Stmts $!accessor-qast;

    # Enclosing parametric role captured at BEGIN-time so the package can
    # register itself as an instantiation lexical on that role if it ends up
    # archetypally generic after composition.
    has Mu $!generics-pad;

    # The variable holding the closure of the body, which the block evaluating
    # the package binds on each entry and calls. It is a lexical when the
    # package runs in a block the tree does not show.
    has str $!frame-variable;
    has int $!in-hidden-block;

    method new(          str :$scope,
               RakuAST::Name :$name,
          RakuAST::Signature :$parameterization,
                        List :$traits,
               RakuAST::Code :$body,
                          Mu :$attribute-type,
                          Mu :$how,
                          Mu :$declarator-how,
                         Str :$repr,
                        Bool :$augmented,
                        Bool :$is-stub,
                        Bool :$is-require-stub,
                         str :$parsed-declarator,
    RakuAST::Doc::Declarator :$WHY
    ) {
        my $obj := nqp::create(self);
        $obj.set-scope($scope);
        nqp::bindattr($obj,RakuAST::Package,'$!name',$name // RakuAST::Name);
        nqp::bindattr($obj,RakuAST::Package,'$!attribute-type',$attribute-type);
        nqp::bindattr($obj,RakuAST::Package,'$!how',$how);
        nqp::bindattr($obj,RakuAST::Package,'$!declarator-how',$declarator-how);
        nqp::bindattr($obj,RakuAST::Package,'$!repr',$repr // Str);
        nqp::bindattr($obj,RakuAST::Package,'$!augmented',$augmented // False);
        nqp::bindattr($obj,RakuAST::Package,
          '$!is-require-stub',$is-require-stub // False
        );
        nqp::bindattr($obj,RakuAST::Package,'$!is-stub',$is-stub // False);
        nqp::bindattr_s($obj,RakuAST::Package,
          '$!parsed-declarator',$parsed-declarator
        );

        $obj.set-traits($traits) if $traits;
        $obj.set-body($body, $parameterization);
        $obj.set-WHY($WHY);

        nqp::bindattr($obj, RakuAST::Package, '$!stub-defused', False);

        $obj
    }

    # The literal declarator string the parser saw, e.g. `monitor` for a
    # custom `EXPORTHOW::DECLARE` keyword. Diagnostics that want to echo
    # what the user typed prefer this over `declarator`, which returns
    # the AST class's static name.
    method parsed-declarator() { $!parsed-declarator || self.declarator }

    # The meta-object the package is made with: the one given as `how`,
    # else the one its declarator stands for, else the default.
    method how() {
        nqp::eqaddr($!how,NQPMu)
          ?? nqp::eqaddr($!declarator-how,NQPMu)
            ?? self.default-how
            !! $!declarator-how
          !! $!how
    }

    # The meta-object the declarator stands for, which the .raku does not
    # write. The parser passes it as `declarator-how`. A package given
    # neither this nor `how` resolves it from the use statements in scope
    # and stands for the default until then. Mu for a package given `how`.
    method declarator-how() {
        nqp::eqaddr($!how,NQPMu)
          ?? nqp::eqaddr($!declarator-how,NQPMu)
            ?? self.default-how
            !! $!declarator-how
          !! Mu
    }

    method attribute-type() {
        nqp::eqaddr($!attribute-type,NQPMu) ?? Attribute !! $!attribute-type
    }

    # Resolves the meta-object and the attribute type a package built as a
    # tree was not given from the use statements in scope, as the parser
    # resolves them apart. A declarator other than the one the node class
    # names is a sorry when none declared it. It must run before anything
    # asks for the meta-object, which is made once.
    method IMPL-RESOLVE-DECLARATOR(RakuAST::Resolver $resolver) {
        if nqp::eqaddr($!declarator-how,NQPMu) {
            my str $declarator := self.parsed-declarator;
            if nqp::eqaddr($!attribute-type,NQPMu) {
                my $found := $resolver.resolve-exporthow($declarator ~ '-attr');
                nqp::bindattr(self,RakuAST::Package,
                  '$!attribute-type',nqp::atpos($found,0)
                ) if $found;
            }

            if nqp::eqaddr($!how,NQPMu) {
                my $found := $resolver.resolve-exporthow($declarator);
                if $found {
                    nqp::bindattr(self,RakuAST::Package,
                      '$!declarator-how',nqp::atpos($found,0)
                    );
                }
                else {
                    nqp::bindattr(self,RakuAST::Package,
                      '$!declarator-how',self.default-how
                    );
                    self.add-sorry(
                      $resolver.build-exception('X::Comp::AdHoc',
                        :payload("Cannot resolve meta-object for $declarator")
                      )
                    ) if $declarator ne self.declarator;
                }
            }
        }
        Nil
    }

    # The scope of the package holds the meta-object lexicals for the body,
    # so it hides them from the header as the body does.
    method IMPL-HIDES-META-NAME(str $name) {
        $!body.IMPL-HIDES-META-NAME($name)
    }

    # Whether a name is one the body of a package declares for the meta-object
    # of the package.
    method IMPL-IS-META-NAME(str $name) {
        my constant ROOTS := nqp::hash(
           '$?PACKAGE', 0,  '$?CLASS', 0,  '$?ROLE', 0,  '$?MODULE', 0,
          '::?PACKAGE', 0, '::?CLASS', 0, '::?ROLE', 0, '::?MODULE', 0
        );
        nqp::existskey(ROOTS,$name)
    }

    # Informational methods
    method declarator()  { "package"             }
    method dba()         { "package"             }
    method default-how() { Metamodel::PackageHOW }

    method allowed-scopes() {
        self.IMPL-WRAP-LIST(self.ALLOWED-SCOPES)
    }
    method default-scope()       { 'our' }
    method can-have-methods()    { False }
    method can-have-attributes() { False }

    method parameterization() { Mu }

    method creates-block() { False }

    # While a package may be declared `my`, its installation semantics are
    # more complex, and thus handled as a BEGIN-time effect. (For example,
    # `my Foo::Bar { }` should not create a lexical symbol Foo::Bar.)
    method is-simple-lexical-declaration() { False }

    # Setter methods
    method set-body(RakuAST::Code $body, RakuAST::Signature $signature) {
        nqp::bindattr(self,RakuAST::Package,
          '$!body',$body // RakuAST::Block.new
        );
        $!body.IMPL-SET-HEADER(self);
        Nil
    }

    method set-repr(Str $repr) {
        nqp::bindattr(self,RakuAST::Package,'$!repr',$repr);
    }

    method set-is-stub(Bool $is-stub) {
        nqp::bindattr(self,RakuAST::Package,
          '$!is-stub',$is-stub ?? True !! False
        );
    }

    method defuse-stub() {
        nqp::bindattr(self,RakuAST::Package,'$!stub-defused',True);
    }

    method IMPL-CAN-INTERPRET()  { True }
    method ALLOWED-SCOPES() { <anon augment my our unit> }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-RESOLVE-DECLARATOR($resolver);
        self.IMPL-SET-PENDING-COLONPAIRS($resolver, $context);

        my $name := $!name;
        if $!augmented {
            if $name {
                my $resolved := $resolver.resolve-name($name);
                if $resolved {
                    unless $resolved.compile-time-value.HOW.archetypes.augmentable {
                        self.add-sorry(
                          $resolver.build-exception(
                            'X::Syntax::Augment::Illegal',
                            :package($name.canonicalize)
                          )
                        );
                        $resolver.add-node-with-check-time-problems(self);
                    }
                    self.set-resolution($resolved);
                }
                else {
                    self.add-sorry(
                      $resolver.build-exception('X::Augment::NoSuchType',
                        :package($name.canonicalize),
                        :package-kind(self.parsed-declarator)
                      )
                    );
                    $resolver.add-node-with-check-time-problems(self);
                }
            }
            else {
                self.add-sorry(
                  $resolver.build-exception('X::Anon::Augment',
                    :package-kind(self.parsed-declarator)
                  )
                );
                $resolver.add-node-with-check-time-problems(self);
            }
        }
        elsif $name {
            my $full-name := self.IMPL-FULL-NAME($resolver);

            # First try to find it using the fully qualified name. A bare
            # GLOBAL declaration reduces to an empty name here, which is not a
            # resolvable constant; the illegal-name check reports it later.
            my $resolved := $full-name.is-empty
              ?? Nil
              !! $resolver.resolve-name-constant(
                   $full-name, :current-scope-only(self.scope eq 'my')
                 );

            # If not found try locally using just the declared name
            $resolved := $resolver.resolve-name-constant(
              $name, :current-scope-only
            ) unless nqp::isconcrete($resolved);

            if $resolved {
                my $meta := $resolved.compile-time-value;
                my $how  := $meta.HOW;
                if $how.HOW.name($how) ne 'Metamodel::PackageHOW' {
                    self.defuse-stub;
                    $resolved.package.defuse-stub if nqp::istype(
                      $resolved,RakuAST::Declaration::LexicalPackage
                    );

                    # Note: this won't find role groups as they are not
                    # Composing. That's ok as we do not need to re-use the
                    # stub's meta object for roles.
                    self.set-resolution($resolved)
                      if nqp::can($how,'is_composed')
                      && !$how.is_composed($meta);
                }
            }
        }

    }

    method attach-target-names() { <package also> }

    method IMPL-GENERATE-LEXICAL-DECLARATION(str $name, Mu $type-object) {
        $type-object := self.stubbed-meta-object
          if nqp::eqaddr($type-object,Mu);

        RakuAST::Declaration::LexicalPackage.new(
          lexical-name       => $name,
          compile-time-value => $type-object,
          package            => self
        )
    }

    method IMPL-FULL-NAME($resolver) {
        my $name := $!name;
        my $current := $resolver.current-package;
        my $full-name := nqp::eqaddr($current,$resolver.get-global)
          ?? $name.is-global-lookup
            ?? $name.without-first-part
            !! $name
          !! $name.qualified-with(
                RakuAST::Name.from-identifier-list(
                  nqp::split('::',$current.HOW.name($current))
                )
             );
    }

    method ensure-installed(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        unless $!installed {
            nqp::bindattr(self, RakuAST::Package, '$!installed', True);

            # Install the symbol.
            my str $scope := self.scope;
            $scope := 'our' if $scope eq 'unit';

            my $name := $!name;
            if nqp::isconcrete($name) && $name.is-installable {

                # Require stubs and resolved stub declarations can hand back
                # the meta-object in a container; naming it through the
                # container would stamp Scalar's debug name and Stash instead.
                my $type-object := nqp::decont(
                  self.stubbed-meta-object(:$resolver, :$context)
                );
                my $full-name := self.IMPL-FULL-NAME($resolver);

                # A HOW written in Raku receives the name its type is created
                # with through a Raku signature, which boxes it, and its own
                # methods read the attribute back expecting a value they can
                # call methods on. Rename it with the flavour it already holds
                # rather than always with a raw VM string.
                my $current-name := $type-object.HOW.name($type-object);
                my str $full-str := $full-name.canonicalize(:colonpairs(0));

                # A package that defines a stub declared in the header of the
                # package around it keeps the name and place of the stub.
                unless self.is-resolved
                  && !$!augmented
                  && $current-name ne $full-str
                  && nqp::eqaddr(
                       $type-object,nqp::decont(self.resolved-value)
                     ) {
                    $type-object.HOW.set_name(
                      $type-object,
                      nqp::istype($current-name,Str)
                        ?? nqp::box_s($full-str, Str)
                        !! $full-str
                    );

                    # Update the Stash's name, too.
                    nqp::bindattr_s($type-object.WHO,Stash,
                      '$!longname',$type-object.HOW.name($type-object)
                    );

                    self.install-in-scope($resolver, $scope, $name, $full-name);
                }
            }

            self.install-extra-declarations($resolver);
        }
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my $body := $!body;

        # In case it's the default generated by set-body
        $body.to-begin-time($resolver, $context);

        self.ensure-installed($resolver, $context);

        self.IMPL-DOCUMENT-AT-BEGIN;

        # Apply any traits with the body in scope but its meta-object names
        # hidden, as the body holds what a trait argument declares. While
        # parsing, this body is a stub and the parser enters the parsed one
        # around this.
        $resolver.push-scope($!body);
        $body.IMPL-SET-VISITING-HEADER(1);
        self.apply-traits($resolver, $context, self);
        $body.IMPL-SET-VISITING-HEADER(0);
        $resolver.pop-scope;

        # Remember the enclosing parametric role, if any, so that we can
        # register an instantiation lexical with it once the type is composed.
        # We cannot add to the role's body directly here: for the outer role,
        # $ast.set-body(...) in Raku/Actions.nqp has not yet run, so self.body
        # still refers to the stub body that will be discarded. The Role
        # collects the request and applies it during additional-body-lexicals
        # (which runs after the body replacement).
        unless nqp::istype(self, RakuAST::Role) {
            my $pad := $resolver.find-attach-target('generics-pad');
            nqp::bindattr(self,RakuAST::Package,'$!generics-pad',$pad)
              if $pad;
        }
    }

    # Shared archetype filter used by both the declaration side
    # (IMPL-MAYBE-REGISTER-INSTANTIATION-LEXICAL below) and the reference
    # side (RakuAST::Type::Simple.IMPL-EXPR-QAST). A type is eligible for
    # `!INS_OF_<fullname>` registration exactly when its archetypes are
    # generic, nominal, and non-parametric. Mirrors the filter traditional
    # grammar uses in src/Perl6/Actions.nqp package_def.
    method IMPL-IS-INSTANTIATION-REGISTRABLE(Mu $type) {
        nqp::can((my $how := $type.HOW),'archetypes')
          && (my $archetypes := $how.archetypes($type)).generic
          && $archetypes.nominal
          && nqp::not_i(
               nqp::can($archetypes,'parametric') && $archetypes.parametric
             )
    }

    # After the package has been composed, if the type ended up archetypally
    # generic/nominal/non-parametric, declare a `!INS_OF_<fullname>` lexical
    # on the enclosing role and register it on the role's
    # instantiation-lexicals list so resolve_instantiations rebinds it per
    # specialization. Called from the base IMPL-COMPOSE, so any
    # RakuAST::Package subclass gets the behavior without its
    # IMPL-COMPOSE override needing to remember.
    method IMPL-MAYBE-REGISTER-INSTANTIATION-LEXICAL() {
        if $!generics-pad {
            my $type := self.stubbed-meta-object;
            $!generics-pad.IMPL-QUEUE-INSTANTIATION-LEXICAL(
              RakuAST::VarDeclaration::Implicit::Constant.new(
                scope => 'my',
                name  => '!INS_OF_' ~ $type.HOW.name($type),
                value => $type
              )
            ) if RakuAST::Package.IMPL-IS-INSTANTIATION-REGISTRABLE($type);
        }
        Nil
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my $name := $!name;
        if nqp::isconcrete($name)
          && !$name.is-empty
          && $name.has-colonpairs {
            for self.IMPL-UNWRAP-LIST($name.colonpairs) {
                my $key := $_.key;
                if $key ne 'ver' && $key ne 'api' && $key ne 'auth' {
                    self.add-sorry(
                      $resolver.build-exception(
                        'X::Syntax::'
                          ~ ($!augmented ?? 'Augment' !! 'Type')
                          ~ '::Adverb',
                        adverb => $key
                      )
                    );
                }
                elsif $!augmented && $key eq 'auth' {
                    self.add-sorry(
                      $resolver.build-exception('X::Syntax::Augment::Adverb',
                        adverb => $key
                      )
                    )
                }
            }
        }

        self.IMPL-COMPOSE-AT-CHECK($resolver, $context);
        self.add-sorry($resolver.convert-exception($!compose-exception))
          if $!compose-exception;

        self.check-scope($resolver, self.declarator);

        self.add-trait-sorries;
        self.add-install-worries;

        # Should be replaced by now
        self.add-sorry(
          $resolver.build-exception('X::Package::Stubbed',
             :packages([$!name.canonicalize])
          )
        ) if $!is-stub
          && !$!stub-defused
          && !$!is-require-stub
          && !self.stubbed-meta-object.HOW.is_composed(self.stubbed-meta-object)
          # No idea why roles are excempt
          && nqp::not_i(nqp::istype(self,RakuAST::Role));

        self.add-sorry(
          $resolver.build-exception('X::TooLateForREPR',
            :type(self.stubbed-meta-object)
          )
        ) if self.is-resolved && $!repr;

        self.IMPL-CHECK-DECLARATIONS($resolver, $context);
    }

    # The body holds what the header declares, the lexical fixups of the roles
    # declared there included.
    method install-extra-declarations(RakuAST::Resolver $resolver) { Nil }

    # The block of the body, which evaluating the package calls. Each entry of
    # the block evaluating the package takes a fresh closure of it.
    method IMPL-QAST-FRAME(RakuAST::IMPL::QASTContext $context) {
        my $body := self.IMPL-QAST-BODY($context, :blocktype<declaration>);
        # The block may be cached from a walk that formed it with another type.
        $body.blocktype('declaration');
        $body
    }

    method IMPL-SET-IN-HIDDEN-BLOCK() {
        nqp::bindattr_i(self,RakuAST::Package,'$!in-hidden-block',1);
        Nil
    }

    method IMPL-QAST-FRAME-VARIABLE(:$decl) {
        my str $name := $!frame-variable;
        if nqp::isnull_s($name) || $name eq '' {
            $name := QAST::Node.unique('!package_frame_');
            nqp::bindattr_s(self,RakuAST::Package,'$!frame-variable',$name);
        }
        my $var := QAST::Var.new(:$name,
          :scope($!in-hidden-block ?? 'lexical' !! 'local')
        );
        $var.decl('var') if $decl;
        $var
    }

    # The block evaluating the package declares the block of its body, so code
    # that only uses the type of the package still has its body.
    method IMPL-QAST-DECLS-WHERE-EVALUATED(
      RakuAST::IMPL::QASTContext $context
    ) {
        QAST::Op.new(:op<bind>,
          self.IMPL-QAST-FRAME-VARIABLE(:decl),
          self.IMPL-QAST-FRAME($context)
        )
    }

    # Need to install the package somewhere
    method install-in-scope(
      RakuAST::Resolver $resolver,
                    str $scope,
          RakuAST::Name $name,
          RakuAST::Name $full-name
    ) {
        self.IMPL-INSTALL-PACKAGE(
          $resolver, $scope, $name, $resolver.current-package, :meta-object(Mu)
        ) if $scope eq 'my' || $scope eq 'our';
    }

    # Declare the lexicals for this type of package
    method declare-lexicals(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.meta-object-as-lexicals($resolver, 'PACKAGE', :$context);
        self.meta-object-as-lexicals($resolver, 'CLASS', :$context)
          unless self.declarator eq 'package';
    }

    # Helper method to create $?CLASS ::?CLASS and similar
    method meta-object-as-lexicals(
      RakuAST::Resolver  $resolver,
                    str  $root,
                        :$context
    ) {
        for '$?', '::?' {
            $resolver.declare-lexical(
              self.implicit-constant($_ ~ $root, :$resolver, :$context)
            );
        }
    }

    # Helper method to create $?CLASS ::?CLASS and similar
    method meta-object-as-body-lexicals(str $root, :$resolver, :$context) {
        my $body := self.body;
        for '$?', '::?' {
            $body.add-generated-lexical-declaration(
              self.implicit-constant($_ ~ $root, :$resolver, :$context)
            )
        }
    }

    # Helper method to define an implicit constant for the meta object
    method implicit-constant(str $name, :$resolver, :$context) {
        RakuAST::VarDeclaration::Implicit::Constant.new(
          name  => $name,
          value => self.stubbed-meta-object(:$resolver, :$context)
        ).IMPL-SET-META-OBJECT-OF-PACKAGE
    }

    method PRODUCE-STUBBED-META-OBJECT(:$resolver, :$context) {
        if self.is-resolved {
            self.resolved-value;
        }
        elsif $!augmented && nqp::istype(self, RakuAST::Role) {
            Nil # Will report the error a little later
        }
        else {
            my $name := $!name;

            # Create the type object and return it; this stubs the type.
            # Colonpair values evaluate against $resolver/$context when present.
            my %options;
            nqp::bindkey(%options,'name',$name.canonicalize)
              if nqp::isconcrete($name) && $name.is-installable;
            nqp::bindkey(%options,'repr',$!repr) if $!repr;

            if $name {
                my @colonpairs := $name.IMPL-UNWRAP-LIST($name.colonpairs);
                if nqp::elems(@colonpairs) {
                    my int $has-context :=
                      nqp::isconcrete($resolver) && nqp::isconcrete($context);
                    my $Failure := $has-context
                      ?? $resolver.type-from-setting('Failure')
                      !! nqp::null;
                    my @pending;
                    for @colonpairs {
                        my $key := $_.key;
                        my $value;
                        if $has-context {
                            $value := self.IMPL-EVAL-COLONPAIR(
                              $_, $resolver, $context, $Failure
                            );
                        }
                        elsif nqp::istype($_,RakuAST::ColonPair::Variable) {
                            nqp::die("RakuAST::Package.stubbed-meta-object: package with colonpairs `"
                              ~ $name.canonicalize
                              ~ "' requires resolver and context, but caller did not pass them");
                        }
                        elsif !$_.IMPL-CAN-INTERPRET {
                            nqp::push(@pending,$_);
                            next;
                        }
                        else {
                            $value := $_.IMPL-EVAL-COLONPAIR-VALUE(
                              RakuAST::Resolver, RakuAST::IMPL::QASTContext
                            );
                        }

                        unless $key eq 'auth' && nqp::eqaddr($value,Nil) {
                            nqp::bindkey(%options,$key,
                              $key eq 'ver' || $key eq 'api'
                                ?? Version.new($value)
                                !! $value
                            );
                        }
                    }
                    nqp::bindattr(self,RakuAST::Package,
                      '$!pending-colonpairs',@pending
                    ) if nqp::elems(@pending);
                }
            }
            my $meta-object := self.how.new_type(|%options);
            if $!is-require-stub {
                my $cont := nqp::create(Scalar);
                nqp::bindattr($cont,Scalar,'$!value',$meta-object);
                nqp::bindattr($cont,Scalar,'$!descriptor',
                  ContainerDescriptor::Untyped.new(
                    :of(Mu), :default(Mu), :!dynamic
                  )
                );
                $meta-object := $cont;
            }
            $meta-object
        }
    }

    # IMPL-BEGIN asks a package for its type before it visits the name, so a
    # colonpair is brought to BEGIN time here first.
    method IMPL-EVAL-COLONPAIR(
              RakuAST::ColonPair $colonpair,
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context,
                              Mu $Failure
    ) {
        $colonpair.IMPL-BEGIN($resolver, $context);
        $colonpair.IMPL-EVAL-COLONPAIR-VALUE-OR-RETHROW(
          $resolver, $context, $Failure
        )
    }

    method IMPL-SET-PENDING-COLONPAIRS(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        if (my $pending := $!pending-colonpairs) {
            my $type := nqp::decont(self.stubbed-meta-object);
            my $how := $type.HOW;
            my $Failure := $resolver.type-from-setting('Failure');
            for $pending {
                my $key := $_.key;
                my $value := self.IMPL-EVAL-COLONPAIR(
                  $_, $resolver, $context, $Failure
                );

                # Another key such as name would call set_name.
                my str $setter := 'set_' ~ $key;
                $how."$setter"(
                  $type, $key eq 'auth' ?? $value !! Version.new($value)
                ) if ($key eq 'ver' || $key eq 'auth' || $key eq 'api')
                  && nqp::can($how,$setter)
                  && nqp::not_i($key eq 'auth' && nqp::eqaddr($value, Nil));
            }
            nqp::bindattr(self,RakuAST::Package,'$!pending-colonpairs',Mu);
        }
        Nil
    }

    # A failed compose still produces the type. A CATCH directly in the
    # method body would make the method return when it handles the
    # exception, so the compose sits in its own block.
    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        my $type := self.stubbed-meta-object(:$resolver, :$context);
        {
            CATCH {
                nqp::bindattr(self,RakuAST::Package,'$!compose-exception',$_)
            }
            self.IMPL-COMPOSE-TYPE($type, :$resolver, :$context);
        }
        $type
    }

    # Compose $type via its HOW. When $resolver/$context are present,
    # hand the MOP a transient CompilerServices and capture the
    # resulting accessor QAST onto $!accessor-qast before the services
    # go out of scope. Without context the MOP falls back to runtime
    # closure accessors; functionally equivalent, slower.
    method IMPL-COMPOSE-TYPE(Mu $type, :$resolver, :$context) {

        if nqp::isconcrete($resolver) && nqp::isconcrete($context) {
            my $cs := RakuAST::CompilerServices.new(self, $resolver, $context);
            $type.HOW.compose($type, :compiler_services($cs));
            nqp::bindattr(self,RakuAST::Package,'$!accessor-qast',
              $cs.IMPL-GET-QAST
            );
            $cs.IMPL-RELEASE;
        }
        else {
            $type.HOW.compose($type);
        }
    }

    method apply-implicit-block-semantics(:$resolver, :$context) {
        unless $!block-semantics-applied {
            # A tree applies block semantics before its parse time. The
            # lexicals made here capture the meta-object, so the declarator
            # is resolved first.
            self.IMPL-RESOLVE-DECLARATOR($resolver)
              if nqp::isconcrete($resolver);
            self.meta-object-as-body-lexicals('PACKAGE', :$resolver, :$context);
            self.additional-body-lexicals(:$resolver, :$context);

            nqp::bindattr(self,RakuAST::Package,'$!block-semantics-applied',1);
        }
    }

    # Add any additional lexicals to the body
    method additional-body-lexicals(:$resolver, :$context) {
        self.meta-object-as-body-lexicals('CLASS', :$resolver, :$context)
          unless self.declarator eq 'package';
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my $type-object := self.meta-object;
        $context.ensure-sc($type-object);
        QAST::Stmts.new(
          QAST::Op.new(:op<call>,
            self.IMPL-QAST-FRAME-VARIABLE
          ),
          QAST::WVal.new(:value($type-object))
        )
    }

    method IMPL-QAST-BODY(
      RakuAST::IMPL::QASTContext  $context,
                             str :$blocktype!
    ) {
        my $body := $!body.IMPL-QAST-BLOCK($context, :$blocktype);

        # Splice in any accessor QAST captured by PRODUCE-META-OBJECT;
        # absent on the degraded compose path. The body's cached block
        # survives a re-formation of an enclosing routine, so this can
        # run against the same block twice and the splice goes in once.
        if nqp::isconcrete(my $qast := $!accessor-qast)
          && $qast.elems
          && !$body.ann('accessor-qast-added') {
            $body.annotate('accessor-qast-added', 1);
            nqp::atpos($body,0).push($qast);
        }
        $body
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        self.compile-time-value
    }

    method IMPL-COMPOSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # $resolver/$context are mandatory here: this is the first
        # meta-object access for the package and fills the cache. A bare
        # call would cache the degraded compose and starve later callers
        # of accessor QAST.
        self.meta-object(:$resolver, :$context);
        self.IMPL-MAYBE-REGISTER-INSTANTIATION-LEXICAL;
    }

    # A body that failed leaves the type uncomposed with the members it
    # attached. Dropping it from its stash makes a later declaration of the
    # name create a new type, while this compunit still finds it lexically.
    method IMPL-WITHDRAW-FAILED(RakuAST::Resolver $resolver) {
        unless $!augmented {
            my $type  := self.stubbed-meta-object;
            my @parts := nqp::split('::',$type.HOW.name($type));
            my $final := nqp::pop(@parts);
            my %stash := $resolver.IMPL-STASH-HASH($resolver.get-global);

            for @parts {
                %stash := $resolver.IMPL-STASH-HASH(
                  nqp::ifnull(nqp::atkey(%stash,$_),(return Nil))
                );
            }

            nqp::deletekey(%stash,$final)
              if nqp::eqaddr(nqp::atkey(%stash,$final),$type);
        }
        Nil
    }

    # A tree built by hand composes when its meta-object is first made,
    # which has to happen during CHECK for a failed compose to be reported.
    # A stub stays uncomposed for the stubbed package check. A pending BEGIN
    # time error leaves the package uncomposed, as the parser does after an
    # error in a package body, so that its compose adds no further error.
    method IMPL-COMPOSE-AT-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.meta-object(:$resolver, :$context)
          unless $!is-stub || $resolver.deferred-begin-sorries;
        Nil
    }

    # Only a type that compose produced gets a $=pod entry. A class stub
    # gets one once its definition composed the type. A role stub gets one
    # as it is, since the role's type stays uncomposed.
    method IMPL-DOC-META-OBJECT(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-COMPOSE-AT-CHECK($resolver, $context);
        my $type := self.stubbed-meta-object;
        $!is-stub
          ?? nqp::istype(self,RakuAST::Role) || $type.HOW.is_composed($type)
            ?? $type
            !! Mu
          !! self.has-meta-object && !$!compose-exception
            ?? $type
            !! Mu
    }

    # The body visits the traits, as it holds what they declare.
    method visit-children(Code $visitor) {
        $visitor($!name)   if nqp::isconcrete($!name);
        $visitor($!body);
        $visitor(self.WHY) if nqp::isconcrete(self.WHY);
    }

    method needs-sink-call() { False }
}

#-------------------------------------------------------------------------------
# Role for handling package types that can have methods and attributes
# attached to it

class RakuAST::Package::Attachable
  is RakuAST::Package
{
    # Methods and attributes are not directly added, but rather thorugh the
    # attach target mechanism. Attribute usages are also attached for checking
    # after compose time.
    has Mu $.attached-attributes;
    has Mu $!attached-attribute-usages;
    has Mu $!role-group;

    method new(          str :$scope,
               RakuAST::Name :$name,
          RakuAST::Signature :$parameterization,
                        List :$traits,
               RakuAST::Code :$body,
                          Mu :$attribute-type,
                          Mu :$how,
                          Mu :$declarator-how,
                         Str :$repr,
                        Bool :$augmented,
                        Bool :$is-stub,
                         str :$parsed-declarator,
    RakuAST::Doc::Declarator :$WHY
    ) {
        my $obj := nqp::create(self);
        $obj.set-scope($scope);
        nqp::bindattr($obj,RakuAST::Package,'$!name',$name // RakuAST::Name);
        nqp::bindattr($obj,RakuAST::Package,'$!attribute-type',$attribute-type);
        nqp::bindattr($obj,RakuAST::Package,'$!how',$how);
        nqp::bindattr($obj,RakuAST::Package,'$!declarator-how',$declarator-how);
        nqp::bindattr($obj,RakuAST::Package,'$!repr',$repr // Str);
        nqp::bindattr($obj,RakuAST::Package,'$!augmented',$augmented // False);
        nqp::bindattr_s($obj,RakuAST::Package,
          '$!parsed-declarator',$parsed-declarator
        );
        nqp::bindattr($obj,RakuAST::Package,'$!is-stub',$is-stub // False);

        $obj.set-traits($traits) if $traits;
        $obj.set-body($body, $parameterization);
        $obj.set-WHY($WHY);

        # Set up internal defaults
        nqp::bindattr($obj, RakuAST::Package::Attachable,
          '$!attached-attributes', []);
        nqp::bindattr($obj, RakuAST::Package::Attachable,
          '$!attached-attribute-usages', {});
        nqp::bindattr($obj, RakuAST::Package::Attachable,
          '$!role-group', Mu);

        $obj
    }

    method can-have-methods()    { True }
    method can-have-attributes() { True }

    # Added right away so that BEGIN time code later in the package body
    # can call the method on the type before it is composed.
    method ATTACH-METHOD(RakuAST::Methodish $method) {
        my str $adder := nqp::istype($method,RakuAST::Method)
          && $method.private
          ?? "add_private_method"
          !! nqp::istype($method,RakuAST::Method)
            && $method.meta
            ?? "add_meta_method"
            !! $method.multiness eq 'multi'
              ?? "add_multi_method"
              !! "add_method";

        my $type := self.stubbed-meta-object;
        $type.HOW."$adder"(
          $type, $method.name.canonicalize, $method.meta-object
        );
        Nil
    }

    method ATTACH-ATTRIBUTE(RakuAST::VarDeclaration::Simple $attribute) {
        nqp::push($!attached-attributes, $attribute);
        my $type := self.stubbed-meta-object;
        $type.HOW.add_attribute($type, $attribute.meta-object);
        Nil
    }

    method ATTACH-ATTRIBUTE-USAGE(RakuAST::Var::Attribute $attribute) {
        nqp::bindkey($!attached-attribute-usages, $attribute.name, $attribute);
        Nil
    }

    # Stop checking the usages of attributes that were declared
    method PRODUCE-META-ATTACHABLES($type, $how) {
        my $usages := $!attached-attribute-usages;
        for $!attached-attributes {
            # attribute defined means we don't need to check it anymore
            nqp::deletekey($usages,$_.name);

            # TODO: create method POPULATE here
        }
    }
}

#-------------------------------------------------------------------------------
# Specific logic to handle roles

class RakuAST::Role
  is RakuAST::Package::Attachable
{
    has List $.instantiation-lexicals;
    has List $!pending-ins-lexicals;

    has RakuAST::LexicalFixup $!fixup;

    method declarator()  { "role"                       }
    method default-how() { Metamodel::ParametricRoleHOW }
    method attach-target-names() { <package also generics-pad> }

    # The lexical fixup declares the body in the scope the role is declared
    # in, so evaluating the role gives just its type object.
    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my $type-object := self.meta-object;
        $context.ensure-sc($type-object);
        QAST::WVal.new(:value($type-object))
    }

    # Called twice: once from Package.new with no real body, then again
    # from package-def with the parsed body.
    method set-body(RakuAST::Code $role-body, RakuAST::Signature $signature) {
        # The body of a role is internally a Sub that has the parameterization
        # of the role as the signature.  This allows a role to be selected
        # using ordinary dispatch semantics.  The statement list gets a return
        # value added, so that the role's meta-object and lexpad are returned.
        nqp::bindattr(self,RakuAST::Role,
          '$!fixup',RakuAST::LexicalFixup.new(self)
        ) unless $!fixup;

        nqp::bindattr(self,RakuAST::Role,'$!instantiation-lexicals',[])
          unless nqp::isconcrete($!instantiation-lexicals);

        unless $signature {
            $signature := $role-body
              ?? $role-body.signature
              !! RakuAST::Signature.new;
        }

        my $body-node := $role-body // RakuAST::RoleBody.new(:$signature);
        $body-node.set-fixup($!fixup);
        $body-node.set-name(self.name);
        $body-node.set-signature($signature);

        if $role-body {
            for $signature.IMPL-UNWRAP-LIST($signature.parameters) {
                $_.set-owner($role-body);
            }
            my @parameters;
            $signature.IMPL-COLLECT-PARAMETERS(@parameters);
            for @parameters {
                $_.IMPL-SET-OUTER($role-body) for $_.IMPL-ROUTINES-BOUND-WITH;
            }

            my $body := $role-body.body;
            my $instantiations;
            $body.statement-list.unshift-statement(
              $instantiations := RakuAST::Role::ResolveInstantiations.new(
                $!instantiation-lexicals
              )
            );

            $body.statement-list.add-statement(
              RakuAST::Statement::Expression.new(
                expression => RakuAST::Nqp.new('list',
                  RakuAST::Role::MetaObject.new(self),
                  nqp::elems($!instantiation-lexicals)
                    ?? RakuAST::Role::TypeEnvVar.new(
                         $instantiations.type-env-var
                       )
                    !! RakuAST::Nqp.new('curlexpad')
                )
              )
            );
        }

        nqp::bindattr(self,RakuAST::Package,'$!body',$body-node);
        $body-node.IMPL-SET-HEADER(self);
        Nil
    }

    method parameterization() { self.body.signature }

    method declare-lexicals(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.meta-object-as-lexicals($resolver, 'PACKAGE', :$context);
        self.meta-object-as-lexicals($resolver, 'ROLE', :$context);

        for '$?CLASS', '::?CLASS' {
            $resolver.declare-lexical(
              RakuAST::Type::Capture.from-identifier($_).to-begin-time(
                $resolver, $context
              )
            );
        }
    }

    method install-in-scope(
      RakuAST::Resolver $resolver,
                    str $scope,
          RakuAST::Name $name,
          RakuAST::Name $full-name
    ) {

        # Look up the group under the name this role installs with: a `my` role
        # is lexical under its simple name, else it is in the package under its
        # qualified name.
        my $lexical  := $scope eq 'my';
        my $found    := $resolver.resolve-name-constant(
          $lexical ?? $name !! $full-name,
          :current-scope-only($lexical)
        );
        my $existing := $found ?? $found.compile-time-value !! Mu;

        # A name resolving only to the setting's symbol is shadowed; one
        # declared in this compilation unit is joined (when it is a role group)
        # or, failing that, a redeclaration.
        my $from-setting := $found
          && self.IMPL-SYMBOL-FROM-SETTING($resolver, $full-name, $existing);


        # An existing role group: add ourselves to it. A group created in
        # this compilation unit is joined even when it lives in a setting
        # package's WHO and so resolves as a setting symbol. A genuine
        # setting group is instead shadowed below.
        my $group;
        if nqp::can($existing.HOW,'add_possibility')
          && (!$from-setting || $resolver.is-compunit-role-group($existing)) {
            $group := $existing;
        }

        # A non-package symbol declared in this compilation unit is a
        # redeclaration. A plain package or a setting symbol is instead
        # shadowed by the fresh role group.
        else {
            $resolver.panic(
              $resolver.build-exception('X::Redeclaration',
                :symbol(self.name.canonicalize)
              )
            ) if $found
              && !$from-setting
              && !nqp::istype($existing.HOW,Metamodel::PackageHOW);

            my $group-name := $full-name.canonicalize(:colonpairs(0));
            $group := Metamodel::ParametricRoleGroupHOW.new_type(
              :name($group-name), :repr(self.repr)
            );
            $resolver.register-compunit-role-group($group);
            self.IMPL-INSTALL-PACKAGE(
              $resolver, $scope, $name, $resolver.current-package,
              :meta-object($group),
            );
        }

        # Add ourselves to the role group
        my $type-object := self.stubbed-meta-object;
        $type-object.HOW.set_group($type-object, $group);
        nqp::bindattr(self,RakuAST::Package::Attachable,'$!role-group',$group);
    }

    # Whether $symbol is the symbol the name resolves to in the setting, i.e.
    # nothing in this compilation unit shadows it. While the setting itself is
    # being compiled there is no outer setting, so its own declarations are not
    # shadowable.
    method IMPL-SYMBOL-FROM-SETTING(
      RakuAST::Resolver $resolver,
          RakuAST::Name $full-name,
                     Mu $symbol
    ) {
        $*COMPILING_CORE_SETTING
          ?? False
          !! (my $setting := $resolver.resolve-name-constant-in-setting(
               $full-name
             ))
               && nqp::eqaddr($setting.compile-time-value,$symbol)
    }

    method install-extra-declarations(RakuAST::Resolver $resolver) {
        # We might have declarations from our signature. Need to push them on
        # to the outer scope as the role itself won't generate code for its
        # declarations.
        for self.generated-lexical-declarations {
            $resolver.current-scope.add-generated-lexical-declaration($_);
        }
        my $fixup := self.body.fixup;
        $resolver.current-scope.add-generated-lexical-declaration($fixup)
          if $fixup;
    }

    # The lexical fixup of the role declares its body, which holds its header,
    # so the block evaluating the role declares nothing for it.
    method IMPL-QAST-DECLS-WHERE-EVALUATED(
      RakuAST::IMPL::QASTContext $context
    ) {
        QAST::Stmts.new
    }

    method additional-body-lexicals(:$resolver, :$context) {
        self.meta-object-as-body-lexicals('ROLE', :$resolver, :$context);

        # $?CONCRETIZATION is actually a run-time symbol because it's being
        #v initialized when role is getting specialized. But we make it
        # ?-twigilled to stay in line with $?ROLE, $?CLASS, etc.,
        # and to reduce pollution of lexcial namespace.
        self.body.add-generated-lexical-declaration(
          RakuAST::VarDeclaration::Implicit::RoleConcretization.new(
            scope => 'my',
            name  => '$?CONCRETIZATION'
          )
        );

        # Flush any instantiation-lexicals that nested generic packages
        # queued during their own compose. The role's body has been
        # replaced by now (in Raku/Actions.nqp), so adding the lexical
        # declarations here puts them on the body that will actually be
        # emitted, and registering them on $!instantiation-lexicals gets
        # them rebound by resolve_instantiations per specialization.
        if $!pending-ins-lexicals {
            for $!pending-ins-lexicals {
                self.body.add-generated-lexical-declaration($_);
                self.IMPL-ADD-GENERIC-LEXICAL($_);
            }
            nqp::bindattr(self,RakuAST::Role,'$!pending-ins-lexicals',Array);
        }
    }

    # Queue an instantiation-lexical declaration requested by a nested
    # generic-typed package that is being composed before our body has
    # been replaced. additional-body-lexicals (called during the role's
    # apply-implicit-block-semantics) drains the queue. Guards against
    # double-registration by name in case the same package enters
    # IMPL-COMPOSE more than once, which should not happen in practice
    # but would otherwise leak duplicate entries into
    # $!instantiation-lexicals and duplicate lexical decls into the
    # role body.
    method IMPL-QUEUE-INSTANTIATION-LEXICAL(Mu $decl) {
        nqp::bindattr(self,RakuAST::Role,'$!pending-ins-lexicals',[])
          unless nqp::isconcrete($!pending-ins-lexicals);

        my str $name := $decl.name;
        my $pending  := $!pending-ins-lexicals;
        my int $n := nqp::elems($pending);
        my int $i := -1;
        nqp::until(
          nqp::iseq_i(++$i,$n)
            || nqp::iseq_s(nqp::atpos($pending,$i),$name),
          nqp::null
        );

        # Not found
        if nqp::iseq_i($i,$n) {
            my $lexicals := $!instantiation-lexicals;
            $n := nqp::elems($lexicals);
            $i := -1;
            nqp::until(
              nqp::iseq_i(++$i,$n)
                || nqp::iseq_s(nqp::atpos($lexicals,$i),$name),
              nqp::null
            );

            # Still not found, so add
            nqp::push($pending,$decl) if nqp::iseq_i($i,$n);
        }
        Nil
    }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        my $type := self.stubbed-meta-object(:$resolver, :$context);

        unless self.is-stub {
            CATCH {
                nqp::bindattr(self,RakuAST::Package,'$!compose-exception',$_)
            }
            my $how := $type.HOW;
            self.PRODUCE-META-ATTACHABLES($type, $how);
            $how.set_body_block(
              $type, self.body.meta-object(:$resolver, :$context)
            );
            self.IMPL-COMPOSE-TYPE($type, :$resolver, :$context);
            my $group :=
              nqp::getattr(self,RakuAST::Package::Attachable,'$!role-group');
            $group.HOW.add_possibility($group, $type)
              unless nqp::eqaddr($group,Mu);
        }

        $type
    }

    method IMPL-ADD-GENERIC-LEXICAL(Mu $lexical) {
        nqp::bindattr(self,RakuAST::Role, '$!instantiation-lexicals', [])
          unless nqp::isconcrete($!instantiation-lexicals);
        nqp::push($!instantiation-lexicals,$lexical);
    }

    method IMPL-COMPOSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # See Package.IMPL-COMPOSE; $resolver/$context are mandatory and
        # the first meta-object access fills the cache.
        self.meta-object(:$resolver, :$context);

        # The body compiles here ahead of the unit, so a heredoc in it that
        # awaits its text holds that back until the line ends.
        my $body := self.body;
        if $resolver.IMPL-HEREDOCS-AWAITING-BODY
          && RakuAST::Heredoc.IMPL-AWAITING-ANYWHERE-IN($body) {
            my $at-close := $resolver.clone;
            $resolver.IMPL-AFTER-HEREDOC-BODIES(-> {
                $body.IMPL-FINISH-ROLE-BODY($at-close, $context)
            });
        }
        else {
            $body.IMPL-FINISH-ROLE-BODY($resolver, $context);
        }
    }
}

class RakuAST::Role::ResolveInstantiations
  is RakuAST::Statement
{
    has List $.instantiation-lexicals;
    has str  $.type-env-var;

    method new(@instantiation-lexicals) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Role::ResolveInstantiations,
          '$!instantiation-lexicals',@instantiation-lexicals
        );
        nqp::bindattr_s($obj,RakuAST::Role::ResolveInstantiations,
          '$!type-env-var',QAST::Node.unique('__typeenv_')
        );
        $obj
    }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context) {
        if nqp::elems($!instantiation-lexicals) {
            my @names;
            for $!instantiation-lexicals {
                nqp::push(@names,$_.lexical-name);
            }
            $context.ensure-sc(@names);
            QAST::Op.new(:op<bind>,
              QAST::Var.new(:name($!type-env-var), :scope<local>, :decl<var>),
              QAST::Op.new(:op<callmethod>, :name<resolve_instantiations>,
                QAST::Op.new(:op<how>,
                  QAST::Var.new(:name<::?ROLE>, :scope<lexical>)
                ),
                QAST::Var.new(:name<::?ROLE>, :scope<lexical>),
                QAST::Op.new(:op<curlexpad> ),
                QAST::WVal.new(:value(@names))
              )
            )
        }
        else {
            QAST::Op.new(:op<null>)
        }
    }
}

# The meta-object of a role, for the list its body returns. It is asked for
# when the body is compiled. A role in a tree is given its body before its
# declarator is resolved, and the meta-object is made once.
class RakuAST::Role::MetaObject
    is RakuAST::Expression
{
    has RakuAST::Role $!role;

    method new(RakuAST::Role $role) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Role::MetaObject,'$!role',$role);
        $obj
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my $value := $!role.stubbed-meta-object;
        $context.ensure-sc($value);
        QAST::WVal.new(:$value)
    }
}

class RakuAST::Role::TypeEnvVar
    is RakuAST::Expression
{
    has str $.type-env-var;

    method new(str $type-env-var) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj,RakuAST::Role::TypeEnvVar,
          '$!type-env-var',$type-env-var
        );
        $obj
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
      QAST::Var.new(:name($!type-env-var), :scope<local>)
    }
}

#-------------------------------------------------------------------------------
# Specific logic to handle classes and grammars

class RakuAST::Class
  is RakuAST::Package::Attachable
{
    method declarator()  { "class"             }
    method default-how() { Metamodel::ClassHOW }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        my $type := self.stubbed-meta-object(:$resolver, :$context);
        {
            CATCH {
                nqp::bindattr(self,RakuAST::Package,'$!compose-exception',$_)
            }
            self.PRODUCE-META-ATTACHABLES($type, $type.HOW);
            self.IMPL-COMPOSE-TYPE($type, :$resolver, :$context);
        }
        $type
    }
}

#-------------------------------------------------------------------------------
# Specific logic to handle grammars

class RakuAST::Grammar
  is RakuAST::Class
{
    method declarator()  { "grammar"             }
    method default-how() { Metamodel::GrammarHOW }

    method PERFORM-CHECK(
      RakuAST::Resolver          $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        nqp::findmethod(RakuAST::Class,'PERFORM-CHECK')(
          self, $resolver, $context
        );
        True;
    }
}

#-------------------------------------------------------------------------------
# Specific logic to handle modules

class RakuAST::Module
  is RakuAST::Package
{
    method declarator()  { "module"              }
    method default-how() { Metamodel::ModuleHOW  }

    method declare-lexicals(
      RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.meta-object-as-lexicals($resolver, 'PACKAGE', :$context);
        self.meta-object-as-lexicals($resolver, 'MODULE', :$context);
    }

    method additional-body-lexicals(:$resolver, :$context) {
        self.meta-object-as-body-lexicals('MODULE', :$resolver, :$context);
    }
}

#-------------------------------------------------------------------------------
# Specific logic to handle -knowhow- blocks

class RakuAST::Knowhow
  is RakuAST::Package
{
    method declarator()  { "knowhow"          }
    method default-how() { Metamodel::KnowHOW }
}

#-------------------------------------------------------------------------------
# Specific logic to handle -native- blocks

class RakuAST::Native
  is RakuAST::Package
{
    method declarator()  { "native"             }
    method default-how() { Metamodel::NativeHOW }
}

# For generating accessors
class RakuAST::CompilerServices
{
    has RakuAST::Package           $!package;
    has RakuAST::Resolver          $!resolver;
    has RakuAST::IMPL::QASTContext $!context;
    has QAST::Stmts                $!qast;

    # The one signature the package's accessors share, made from the
    # first accessor's own.
    has Mu $!acc-sig;

    method new(
                RakuAST::Package $package,
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::CompilerServices,'$!package',$package);
        nqp::bindattr($obj,RakuAST::CompilerServices,'$!resolver',$resolver);
        nqp::bindattr($obj,RakuAST::CompilerServices,'$!context',$context);
        nqp::bindattr($obj,RakuAST::CompilerServices,'$!qast',QAST::Stmts.new);
        $obj
    }

    method generate_accessor(
      str $meth_name,
          $package_type,
      str $attr_name,
       Mu $type,
      int $rw
    ) {
        my $resolver := $!resolver;
        my $context  := $!context;

        my $accessor := RakuAST::Method::AttributeAccessor.new(
         name         => RakuAST::Name.from-identifier($meth_name),
         attr-name    => $attr_name,
         type         => $type,
         package-type => $package_type,
         rw           => $rw
        );

        $resolver.push-scope($!package);
        $resolver.push-scope($accessor);

        # No check time: the accessor is fully synthetic, with no user
        # code a check could diagnose.
        $accessor.to-begin-time($resolver, $context);
        $resolver.pop-scope;
        $resolver.pop-scope;

        $!qast.push($accessor.IMPL-QAST-BLOCK($context));
        my $code := $accessor.meta-object;

        # The package's accessors share one signature, with a definite
        # invocant. Composition normalizes every accessor's package to
        # the composing type, so one signature fits them all. The block
        # binds the invocant raw: the definite type informs
        # introspection and derivation, not a run time check, and a
        # type object invocant reaches the body, where the attribute
        # access dies. Mirrors what the legacy frontend installs.
        if nqp::isconcrete($!acc-sig) {
            nqp::bindattr($code,Code,'$!signature',$!acc-sig);
        }
        else {
            my $sig      := nqp::getattr($code,Code,'$!signature');
            my $definite := Metamodel::DefiniteHOW.new_type(
              :base_type($package_type), :definite
            );
            $context.ensure-sc($definite);

            nqp::bindattr(
              nqp::atpos(nqp::getattr($sig,Signature,'@!params'),0),
              Parameter,
              '$!type',
              $definite
            );
            nqp::bindattr(self,RakuAST::CompilerServices,'$!acc-sig',$sig);
        }
        $code
    }

    # Resolve one setting symbol to its compile time value, looking at
    # the enclosing lexical scopes as well when the setting itself is
    # what is compiling. Returns null for a symbol that does not
    # resolve, which during the setting build means the symbol's
    # declaration has not compiled yet.
    method IMPL-SETTING-VALUE(RakuAST::Name $name) {
        my $found := $!resolver.resolve-name-constant-in-setting($name)
          // $!resolver.resolve-name-constant($name);

        nqp::isconcrete($found) && nqp::can($found,'compile-time-value')
          ?? $found.compile-time-value
          !! nqp::null
    }

    # Compile the build plan into a POPULATE method for the composing
    # class, replacing the generic interpretation of the plan that
    # Mu.POPULATE does per object construction. Returns a type object
    # when the plan cannot be compiled, as when it needs a setting
    # symbol that has not compiled yet, in which case the metamodel
    # leaves the class on the generic path.
    method generate_buildplan_executor(Mu $obj, Mu $in-build-plan) {
        my $build-plan := nqp::decont($in-build-plan);
        unless nqp::islist($build-plan) {
            $build-plan := nqp::getattr($build-plan, List, '$!reified');
            return Mu unless nqp::islist($build-plan);
        }

        my int $count := nqp::elems($build-plan);

        # An empty plan gets the one do nothing POPULATE the unit
        # shares, with an Any invocant so any class can hold it.
        unless $count {
            my $shared := $!context.empty-buildplan-method;
            return $shared if nqp::isconcrete($shared);
            my $method := self.IMPL-MAKE-EXECUTOR(Any, nqp::list(),
                nqp::null(), nqp::null(), nqp::null(), nqp::null());
            if nqp::isconcrete($method) {
                # The method serves whichever class has no plan, so its
                # introspective package is Any, like its invocant,
                # rather than the class whose composition made it.
                nqp::bindattr($method, Routine, '$!package', Any);
                $!context.set-empty-buildplan-method($method);
            }
            return $method;
        }

        # The plan decides which setting symbols the compile needs, so
        # a class without a given feature does not pay that symbol's
        # resolution or get declined for its absence.
        my int $needs-true;
        my int $needs-required;
        my int $needs-submethod;
        my int $i := -1;
        while nqp::islt_i($i := nqp::add_i($i, 1), $count) {
            if nqp::islist(my $task := nqp::atpos($build-plan, $i)) {
                my int $code := nqp::atpos($task, 0);
                if $code == 0 || $code == 1100 || $code == 1200 || $code == 1300
                    || $code == 400 || $code == 1400 {
                    my str $sigil := nqp::substr(nqp::atpos($task, 2), 0, 1);
                    $needs-true := 1 if $sigil eq '@' || $sigil eq '%';
                }
                elsif $code == 800 || $code > 1500 && $code < 1600 {
                    $needs-required := 1;
                }
            }
            else {
                $needs-submethod := 1;
            }
        }

        my $True := nqp::null;
        if $needs-true {
            $True := self.IMPL-SETTING-VALUE(
                RakuAST::Name.from-identifier-parts('Bool', 'True'));
            return Mu if nqp::isnull($True);
        }
        my $X-Attribute-Required := nqp::null;
        if $needs-required {
            $X-Attribute-Required := self.IMPL-SETTING-VALUE(
                RakuAST::Name.from-identifier-parts('X', 'Attribute', 'Required'));
            return Mu if nqp::isnull($X-Attribute-Required);
        }
        my $Failure := nqp::null;
        my $return-routine := nqp::null;
        if $needs-submethod {
            $Failure := self.IMPL-SETTING-VALUE(
                RakuAST::Name.from-identifier('Failure'));
            $return-routine := self.IMPL-SETTING-VALUE(
                RakuAST::Name.from-identifier('&return'));
            return Mu if nqp::isnull($Failure) || nqp::isnull($return-routine);
        }

        self.IMPL-MAKE-EXECUTOR($obj, $build-plan,
            $True, $Failure, $X-Attribute-Required, $return-routine)
    }

    method IMPL-MAKE-EXECUTOR(Mu $invocant-base, Mu $build-plan, Mu $True,
            Mu $Failure, Mu $X-Attribute-Required, Mu $return-routine) {
        my $executor := RakuAST::Submethod::BuildPlanExecutor.new(
            :package-type($invocant-base),
            :$build-plan,
            :$True,
            :$Failure,
            :$X-Attribute-Required,
            :$return-routine,
        );
        my $package  := $!package;
        my $resolver := $!resolver;
        my $context  := $!context;

        # The package node's own origin is not attached until its parse
        # action finishes, which is after composition, so the body's
        # origin supplies the file and line.
        my $origin := $package.body.origin // $package.origin;
        $executor.set-origin($origin) if nqp::isconcrete($origin);

        $resolver.push-scope($package);
        $resolver.push-scope($executor);

        # No check time: the method is fully synthetic, with no user
        # code a check could diagnose.
        $executor.to-begin-time($resolver, $context);
        $resolver.pop-scope();
        $resolver.pop-scope();
        $!qast.push: $executor.IMPL-QAST-BLOCK($context);
        my $code := $executor.meta-object;

        # The block binds the invocant raw, so the definite type on
        # the signature informs introspection and derivation, not a
        # run time check. Mirrors what the legacy frontend installs.
        my $definite := Metamodel::DefiniteHOW.new_type(
          :base_type($invocant-base), :definite
        );
        $!context.ensure-sc($definite);
        nqp::bindattr(
          nqp::atpos(
            nqp::getattr(
              nqp::getattr($code,Code,'$!signature'),
              Signature,'@!params'
            ),
            0
          ),
          Parameter,'$!type',$definite
        );

        # Keep the generated frames out of user backtraces, as the
        # legacy frontend does. Cosmetic, so a setting build point
        # where the trait does not resolve yet just skips it.
        my $trait-mod-is := self.IMPL-SETTING-VALUE(
          RakuAST::Name.from-identifier('&trait_mod:<is>')
        );
        $trait-mod-is($code, :hidden-from-backtrace)
          unless nqp::isnull($trait-mod-is);

        $code
    }

    method IMPL-ADD-QAST(QAST::Node $target) {
        $target.push($!qast) if $!qast.elems;
    }

    # Return the accumulated accessor QAST so Package can keep it and
    # discard the transient CompilerServices.
    method IMPL-GET-QAST() { $!qast }

    # Drop all compile-time state. The services land in the slurpy
    # named arguments of metamodel compose methods, and a closure
    # created in such a frame, as a custom HOW adding methods during
    # compose does, keeps the frame - and so this object - in the
    # serialized output. The resolver reaches the setting context,
    # which cannot be serialized.
    method IMPL-RELEASE() {
        nqp::bindattr(self,RakuAST::CompilerServices,
          '$!package',RakuAST::Package
        );
        nqp::bindattr(self,RakuAST::CompilerServices,
          '$!resolver',RakuAST::Resolver
        );
        nqp::bindattr(self,RakuAST::CompilerServices,
          '$!context',RakuAST::IMPL::QASTContext
        );
        nqp::bindattr(self,RakuAST::CompilerServices,'$!qast',QAST::Stmts);
        nqp::bindattr(self,RakuAST::CompilerServices,'$!acc-sig',Mu);
        Nil
    }
}
