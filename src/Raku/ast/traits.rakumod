# Done by everything that can have traits applied to it.
role RakuAST::TraitTarget {
    has Mu   $!traits;
    has List $!trait-sorries;
    has List $!trait-worries;

    # Set the list of traits on this declaration.
    method set-traits(List $traits) {
        my @traits;

        if nqp::isconcrete($traits) {
            for (@traits := self.IMPL-UNWRAP-LIST($traits)) {
                nqp::die(
                  'The traits list can only contain RakuAST::Trait objects, found: '
                    ~ $_.HOW.name($_)
                ) unless nqp::istype($_,RakuAST::Trait);
            }
        }

        nqp::bindattr(self,RakuAST::TraitTarget,'$!traits',@traits);
        Nil
    }

    # Add a trait to this declaration.
    method add-trait(RakuAST::Trait $trait) {
        nqp::push(self.IMPL-TRAITS,$trait);
        Nil
    }

    # Returns the number of traits (can be used as a bool)
    method num-traits() {
        nqp::islist($!traits) && nqp::elems($!traits)
    }

    # Get the list of traits on this declaration.
    method traits() { self.IMPL-WRAP-LIST(self.IMPL-TRAITS) }

    method add-trait-sorries() {
        if $!trait-sorries {
            self.add-sorry($_) for $!trait-sorries;
        }
        if $!trait-worries {
            self.add-worry($_) for $!trait-worries;
        }
    }

    # Apply all traits (and already applied will not be applied again).
    method apply-traits(
               RakuAST::Resolver  $resolver,
      RakuAST::IMPL::QASTContext  $context,
            RakuAST::TraitTarget  $target,
                                 *%named
    ) {
        if $!traits {
            my constant ONCE-TRAITS := nqp::hash(
              'tighter',  0,  'looser', 0,  'equiv', 0,  'rw',   0,  'default', 0,
              'readonly', 0,  'raw',    0,  'assoc', 0,  'pure', 0,  'export',  0,
              'item', 0
            );
            # The parser leaves the dynamic $*PACKAGE bound to the package's
            # AST node, whose .HOW is not the metaclass the type is composed
            # with. Bind it to the package type object so a trait that mixes
            # into $*PACKAGE.HOW reaches the composed metaclass.
            my $*PACKAGE := nqp::istype(self, RakuAST::Package)
              ?? self.compile-time-value
              !! $resolver.current-package;
            my %seen;

            for $!traits {
                $_.apply($resolver, $context, $target, |%named) unless $_.applied;
                CATCH {
                    nqp::bindattr(self,RakuAST::TraitTarget,'$!trait-sorries', [])
                      unless nqp::isconcrete($!trait-sorries);
                    my $ex := nqp::getpayload($_);
                    if $ex {
                        my $XUndeclaredSymbols := $resolver.resolve-name-constant-in-setting(
                          RakuAST::Name.from-identifier-parts('X', 'Inheritance', 'UnknownParent')
                        );
                        if nqp::istype($ex,$XUndeclaredSymbols.compile-time-value) {
                            for $resolver.suggest-typename($ex.parent) {
                                $ex.suggestions.push($_)
                            }
                        }
                    }
                    else {
                        $ex := $resolver.build-exception('X::AdHoc',
                          :payload(nqp::getmessage($_))
                        ) unless nqp::isconcrete($ex);
                    }
                    nqp::push($!trait-sorries,$ex);
                    $resolver.note-deferred-begin-sorry;
                }

                CONTROL {
                    if nqp::getextype($_) == nqp::const::CONTROL_WARN {
                        nqp::bindattr(self,RakuAST::TraitTarget,'$!trait-worries',[])
                          unless nqp::isconcrete($!trait-worries);
                        my $ex := nqp::getpayload($_);
                        $ex := $resolver.build-exception('X::AdHoc',
                          :payload(nqp::getmessage($_))
                        ) unless nqp::isconcrete($ex);
                        nqp::push($!trait-worries, $ex);
                        nqp::resume($_);
                    }
                    nqp::rethrow($_);
                }
                my $name := (try $_.name.canonicalize) // '';
                if nqp::existskey(ONCE-TRAITS,$name) {
                    if nqp::existskey(%seen,$name) {
                        nqp::bindattr(self,RakuAST::TraitTarget,'$!trait-worries',[])
                          unless nqp::isconcrete($!trait-worries);
                        nqp::push(
                          $!trait-worries,
                          $resolver.build-exception('X::AdHoc',
                            :payload("Duplicate '" ~ $_.IMPL-TRAIT-NAME() ~ " $name' trait")
                          )
                        );
                    }

                    # Mark as seen
                    else {
                        nqp::bindkey(%seen,$name,0);
                    }
                }
            }
        }
        Nil
    }

    # Apply the visitor to each trait on this declaration.
    method visit-traits(Code $visitor) {
        for self.IMPL-TRAITS {
            $visitor($_);
        }
    }

    # Return a native list with all traits (possibly 0)
    method IMPL-TRAITS() {
        nqp::islist($!traits)
          ?? $!traits
          !! nqp::bindattr(self,RakuAST::TraitTarget,'$!traits',[])
    }
}

class RakuAST::TraitTarget::Variable
  is RakuAST::Node
  does RakuAST::TraitTarget
  does RakuAST::Meta
  does RakuAST::ImplicitLookups
  does RakuAST::BeginTime
{
    has str $!name;
    has str $!scope;
    has Mu $!cont;
    has Mu $!code-object;
    has Mu $!slash;

    method new(str $name, str $scope, Mu $cont, Mu $code-object, Mu $slash) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj, RakuAST::TraitTarget::Variable, '$!name', $name);
        nqp::bindattr_s($obj, RakuAST::TraitTarget::Variable, '$!scope', $scope);
        nqp::bindattr($obj, RakuAST::TraitTarget::Variable, '$!cont', $cont);
        nqp::bindattr($obj, RakuAST::TraitTarget::Variable, '$!code-object', $code-object);
        nqp::bindattr($obj, RakuAST::TraitTarget::Variable, '$!slash', $slash);
        $obj
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Type::Setting.from-identifier('Variable') ]
    }

    method PERFORM-BEGIN(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
    }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        my $Variable  := self.get-implicit-lookups[0].compile-time-value;
        my $varvar := nqp::create($Variable);
        nqp::bindattr_s($varvar, $Variable, '$!name', $!name);
        nqp::bindattr_s($varvar, $Variable, '$!scope', $!scope);
        nqp::bindattr($varvar, $Variable, '$!var', $!cont);
        nqp::bindattr($varvar, $Variable, '$!block', $!code-object);
        nqp::bindattr($varvar, $Variable, '$!slash', $!slash);
        nqp::assign(
            nqp::getattr($varvar, $Variable, '$!implicit-lexical-usage'),
            True);
        $varvar
    }
}

# The base of all traits.
class RakuAST::Trait
  is RakuAST::Node
  does RakuAST::ImplicitLookups
{
    has int $!applied;

    method IMPL-TRAIT-NAME() {
        nqp::die(self.HOW.name(self) ~ ' does not implement IMPL-TRAIT-NAME')
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Var::Lexical::Constant.new(
            '&trait_mod:<' ~ self.IMPL-TRAIT-NAME() ~ '>'
          ),
        ]
    }

    # Checks if this trait has been applied already.
    method applied() {
        $!applied ?? True !! False
    }

    # Marks the trait as having been applied. Typically used when the trait is
    # specially handled by a construct rather than actually being dispatched
    # to a trait handler (for example, `is repr` on packages).
    method mark-applied() {
        nqp::bindattr_i(self, RakuAST::Trait, '$!applied', 1);
        Nil
    }

    # Forget the application, for a target whose meta-object is made
    # again after the trait changed the one it had.
    method IMPL-CLEAR-APPLIED() {
        nqp::bindattr_i(self, RakuAST::Trait, '$!applied', 0);
        Nil
    }

    # Apply the trait to the specified target. Checks if it has been applied,
    # and then applies it.
    method apply(
               RakuAST::Resolver  $resolver,
      RakuAST::IMPL::QASTContext  $context,
            RakuAST::TraitTarget  $target,
                                 *%named
    ) {
        unless self.applied {
            self.to-begin-time($resolver, $context);
            my $decl-target := RakuAST::Declaration::ResolvedConstant.new(
              compile-time-value => $target.compile-time-value
            );

            my $arglist := self.IMPL-TRAIT-ARGLIST($resolver, $decl-target);
            my $args    := $arglist.ARGS;
            for %named {
                nqp::push(
                  $args,
                  RakuAST::ColonPair::Value.new(
                    key   => nqp::iterkey_s($_),
                    value => nqp::iterval($_)
                  )
                );
            }
            $arglist.IMPL-BEGIN($resolver, $context);
            $target.IMPL-BEGIN-TIME-CALL(
              self.get-implicit-lookups[0],
              $arglist,
              $resolver,
              $context,
              :locus(self)
            );
            self.mark-applied;
        }
    }
}

# The is trait.
class RakuAST::Trait::Is
  is RakuAST::Trait
  does RakuAST::BeginTime
{
    has RakuAST::Name $.name;
    has RakuAST::Expression $.argument;
    has RakuAST::Type $.type;

    method new(
           RakuAST::Name :$name,
           RakuAST::Type :$type,
      RakuAST::Expression :$argument
    ) {
        nqp::die('Must specify a name or a type') unless $name || $type;
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Trait::Is, '$!name', $name // RakuAST::Name);
        nqp::bindattr($obj, RakuAST::Trait::Is, '$!type', $type // RakuAST::Type);
        nqp::bindattr($obj, RakuAST::Trait::Is, '$!argument',
            $argument // RakuAST::Expression);
        $obj
    }

    method new-from-type(RakuAST::Type :$type!, RakuAST::Expression :$argument) {
        self.new(:$type, :$argument)
    }

    method PERFORM-BEGIN(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        # See if the name resolves as a type and commit to that.
        unless $!type {
            my $resolution := $resolver.resolve-name-constant($!name);
            if nqp::istype($resolution, RakuAST::CompileTimeValue) &&
                    !nqp::isconcrete($resolution.compile-time-value) {
                my $type := RakuAST::Type::Simple.new($!name);
                $type.set-resolution($resolution);
                nqp::bindattr(self, RakuAST::Trait::Is, '$!type', $type);
            }
        }
        Nil
    }

    method IMPL-TRAIT-NAME() { 'is' }

    method IMPL-TRAIT-ARGLIST(
      RakuAST::Resolver $resolver,
          RakuAST::Node $target
    ) {
        my @args := [$target];
        if $!type {
            @args.push($!type);
            @args.push($!argument) if $!argument;
        }
        else {
            my $key := $!name.canonicalize;
            @args.push(
              $!argument
                ?? RakuAST::ColonPair::Value.new(
                     key   => $key,
                     value => $!argument
                   )
                !! RakuAST::ColonPair::True.new($key)
            );
        }
        RakuAST::ArgList.new(|@args)
    }

    method visit-children(Code $visitor) {
        $visitor($!name)     if nqp::isconcrete($!name);
        $visitor($!argument) if nqp::isconcrete($!argument);
        $visitor($!type)     if nqp::isconcrete($!type);
    }
}

class RakuAST::Trait::Type
  is RakuAST::Trait
{
    has RakuAST::Type $.type;

    method new(RakuAST::Type $type) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Trait::Type, '$!type', $type);
        $obj
    }

    method IMPL-TRAIT-ARGLIST(
      RakuAST::Resolver $resolver,
          RakuAST::Node $target
    ) {
        RakuAST::ArgList.new($target, $!type)
    }

    method visit-children(Code $visitor) {
        $visitor($!type);
    }
}

# The hides trait.
class RakuAST::Trait::Hides
  is RakuAST::Trait::Type
{
    method IMPL-TRAIT-NAME() { 'hides' }
}

# The does trait.
class RakuAST::Trait::Does
  is RakuAST::Trait::Type
{
    method IMPL-TRAIT-NAME() { 'does' }
}

# The of trait.
class RakuAST::Trait::Of
  is RakuAST::Trait::Type
{
    method IMPL-TRAIT-NAME() { 'of' }
}

# The returns trait.
class RakuAST::Trait::Returns
  is RakuAST::Trait::Type
{
    method IMPL-TRAIT-NAME() { 'returns' }
}

# The will build trait on attributes. For internal usage only.
class RakuAST::Trait::WillBuild
  is RakuAST::Trait
{
    has RakuAST::Expression $.expr;

    method new(RakuAST::Expression $expr) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Trait::WillBuild, '$!expr', $expr);
        $obj
    }

    method IMPL-TRAIT-NAME() { 'will' }

    method IMPL-TRAIT-ARGLIST(
      RakuAST::Resolver $resolver,
          RakuAST::Node $target
    ) {
        RakuAST::ArgList.new(
          $target,
          RakuAST::ColonPair::Value.new(
            key   => 'build',
            value => $!expr
          )
        )
    }

    method visit-children(Code $visitor) {
        $visitor($!expr);
    }
}

# The will trait.
class RakuAST::Trait::Will
  is RakuAST::Trait
{
    has str $.phase;
    has RakuAST::Block $.block;

    method new(str :$phase, RakuAST::Block :$block) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj, RakuAST::Trait::Will, '$!phase', $phase);
        nqp::bindattr($obj, RakuAST::Trait::Will, '$!block', $block);
        $block.IMPL-SET-FIRED-BY-ITS-SCOPE;
        $obj
    }

    method IMPL-TRAIT-NAME() { 'will' }

    method IMPL-TRAIT-ARGLIST(
      RakuAST::Resolver $resolver,
          RakuAST::Node $target
    ) {
        RakuAST::ArgList.new(
          $target, $!block, RakuAST::ColonPair::True.new($!phase)
        )
    }

    method visit-children(Code $visitor) {
        $visitor($!block);
    }
}

class RakuAST::Trait::Handles
  is RakuAST::Trait
{
    has RakuAST::Term $.term;

    method new(RakuAST::Term $term) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Trait::Handles, '$!term', $term);
        $obj
    }

    method IMPL-TRAIT-NAME() { 'handles' }

    method IMPL-TRAIT-ARGLIST(
      RakuAST::Resolver $resolver,
          RakuAST::Node $target
    ) {
        RakuAST::ArgList.new(
          $target,
          RakuAST::Block.new(
            body => RakuAST::Blockoid.new(
              RakuAST::StatementList.new(
                RakuAST::Statement::Expression.new(
                  expression => $!term
                )
              )
            )
          )
        )
    }

    method visit-children(Code $visitor) {
        $visitor($!term);
    }
}

class RakuAST::Trait::Trusts
  is RakuAST::Trait
{
    has RakuAST::Type $.type;

    method new(RakuAST::Type :$type!) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Trait::Trusts, '$!type', $type);
        $obj
    }

    method IMPL-TRAIT-NAME() { 'trusts' }

    method IMPL-TRAIT-ARGLIST(
      RakuAST::Resolver $resolver,
          RakuAST::Node $target
    ) {
        RakuAST::ArgList.new($target, $!type)
    }

    method visit-children(Code $visitor) {
        $visitor($!type) if nqp::isconcrete($!type);
    }
}
