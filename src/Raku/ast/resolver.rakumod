# Role for common resolver functionality
class RakuAST::Resolver {
    # The setting.
    has Mu $.setting;

    # Our outer context. When not an EVAL, this is the same as $!setting.
    has Mu $!outer;

    # For an EVAL run by begin-time effects of enclosing compilations, pairs
    # of the token marking the frames of such a compilation and the context
    # that compilation is compiled in.
    has Mu $!begin-time-outers;

    # Our current idea of the global symbol table.
    has Mu $!global;

    # Current attachment target stacks (a hash keyed on the target name,
    # where each value is a stack, where the top is the active target).
    has Mu $!attach-targets;

    # Packages we're currently in.
    has Mu $!packages;

    # Nodes with check-time problems to report.
    has Mu $!nodes-with-check-time-problems;

    # Nodes that are unresolved after check time.
    has Mu $!nodes-unresolved-after-check-time;

    # The current comp unit's EXPORT package.
    has Mu $!export-package;

    # The EXPORT package of an enclosing compilation, for a nested EVAL.
    has Mu $!enclosing-export-package;

    # Set while the optimize walk runs over a code object ahead of the
    # unit's optimize phase. The scopes enclosing the code object are
    # still being parsed then, so a rewrite, which cannot be undone,
    # waits for the unit's own walk, and a mark is one that walk
    # settles again.
    has int $!ahead-of-unit-walk;

    # Set while such a walk runs and the core setting is compiling
    # itself. The setting's routines are stubs then, so the marks that
    # probe one wait for the unit's own walk as well.
    has int $!structural-walk;

    # In-source `our` package decls seen in this compunit's BEGIN
    # walk. Keyed by install target's `nqp::objectid` plus the final
    # name part so the same trailing name under different `my`-scoped
    # parents in sibling blocks doesn't collide.
    has Mu $!our-package-decl-map;

    # Parametric role groups created in this compunit, keyed by object id.
    has Mu $!compunit-role-groups;

    # Sorries and worries produced by the compiler.
    has Mu $!sorries;
    has Mu $!worries;

    # The declarators use statements took from a module's EXPORTHOW,
    # keyed by the object id of the lexical scope of the use statement. Each
    # value maps a declarator, or its `-attr` companion, to the type the
    # module gave it.
    has Mu $!exporthow;

    # Count of begin-time errors that were deferred as sorries rather than
    # aborting (a trait that died, or a begin-time evaluation on a CheckTime
    # node). A package whose body raises one must not be composed, so a later
    # redeclaration of the same name silently replaces the incomplete one.
    has int $!deferred-begin-sorries;

    method register-compunit-role-group(Mu $group) {
        nqp::bindkey($!compunit-role-groups,nqp::objectid($group),$group);
        Nil
    }
    method is-compunit-role-group(Mu $group --> Bool) {
        nqp::existskey($!compunit-role-groups,nqp::objectid($group))
    }

    method note-deferred-begin-sorry() {
        nqp::bindattr_i(self, RakuAST::Resolver, '$!deferred-begin-sorries',
          nqp::add_i($!deferred-begin-sorries, 1));
        Nil
    }
    method deferred-begin-sorries() { $!deferred-begin-sorries }

    method in-augment-scope() {
        my int $i := nqp::elems($!packages);
        nqp::until(
          nqp::islt_i(--$i,0)
            || nqp::atpos($!packages,$i).augmented,
          nqp::null
        );
        nqp::isge_i($i,0)
    }

    method declare-our-package(
                        Mu $target,
                       str $final,
      RakuAST::Declaration $pkg
    ) {
        # Skip the 6.d `module Foo::Bar { class Foo::Bar { } }`
        # pattern: silent-replace at install time, no tracker entry.
        # Canonical name is only needed when we have an enclosing
        # package to compare against.
        my int $i := nqp::elems($!packages);
        if $i {
            my str $full-name := $pkg.name.canonicalize(:colonpairs(0));
            while $i-- {
                my $enclosing := nqp::atpos($!packages,$i).compile-time-value;
                return NQPMu
                  if nqp::can($enclosing.HOW,'name')
                  && $enclosing.HOW.name($enclosing) eq $full-name;
            }
        }

        my str $key := nqp::objectid($target) ~ '::' ~ $final;
        my $existed := nqp::atkey($!our-package-decl-map, $key);
        nqp::bindkey($!our-package-decl-map,$key,$pkg);

        # Allow stub-then-real: `class Foo { ... }` followed by the
        # real body. Flag only when both sides are non-stub.
        $existed && !$pkg.is-stub && !$existed.is-stub
          ?? $existed
          !! NQPMu
    }

    method IMPL-PACKAGES() { $!packages }

    # The outermost package body between the current scope and the one that
    # declares the name, or among all active scopes when none does, leaving
    # out the body of the declaring package. With $wrapped each entry wraps
    # its scope.
    method IMPL-PACKAGE-BODY-AROUND-IN(Mu $scopes, Str $name, int $wrapped) {
        my @bodies;
        my int $i := nqp::elems($scopes);
        while $i-- {
            my $scope := $wrapped
              ?? nqp::atpos($scopes,$i).scope
              !! nqp::atpos($scopes,$i);
            if nqp::isconcrete(nqp::atpos($scopes,$i).find-lexical($name)) {
                nqp::pop(@bodies) if nqp::elems(@bodies)
                  && nqp::eqaddr(nqp::atpos(@bodies,-1).IMPL-HEADER,$scope);
                last;
            }
            nqp::push(@bodies,$scope) if nqp::isconcrete($scope.IMPL-HEADER);
        }
        nqp::elems(@bodies) ?? nqp::atpos(@bodies,-1) !! Mu
    }

    # Create a shallow clone, but deep clone attach targets and packages
    method clone() {
        my $clone := nqp::clone(self);
        nqp::bindattr_i($clone,RakuAST::Resolver,'$!ahead-of-unit-walk',0);
        nqp::bindattr_i($clone,RakuAST::Resolver,'$!structural-walk',0);
        nqp::bindattr($clone,RakuAST::Resolver,
          '$!attach-targets',nqp::clone($!attach-targets)
        );
        nqp::bindattr($clone,RakuAST::Resolver,
          '$!packages',nqp::clone($!packages)
        );
        nqp::bindattr($clone,RakuAST::Resolver,
          '$!our-package-decl-map',nqp::clone($!our-package-decl-map)
        );
        nqp::bindattr($clone,RakuAST::Resolver,
          '$!compunit-role-groups',nqp::clone($!compunit-role-groups)
        );
        nqp::bindattr($clone,RakuAST::Resolver,
          '$!exporthow',nqp::clone($!exporthow)
        );
        $clone
    }

    method IMPL-CLONE-ATTACH-TARGETS() {
        my %attach-targets;
        my $iter := nqp::iterator($!attach-targets);
        nqp::while(
          $iter,
          nqp::bindkey(
            %attach-targets,
            nqp::iterkey_s(nqp::shift($iter)),
            nqp::clone(nqp::iterval($iter))
          )
        );
        %attach-targets
    }

    # Push an attachment target, so children can attach to it.
    method push-attach-target(RakuAST::AttachTarget $target) {
        my %attach-targets := $!attach-targets;

        for $target.attach-target-names -> str $name {
            my @stack := nqp::atkey(%attach-targets,$name);
            nqp::bindkey(%attach-targets,$name,@stack := [])
              unless nqp::isconcrete(@stack);
            nqp::push(@stack, $target);
        }
        Nil
    }

    # Pop an attachment target, so it will no longer be found.
    method pop-attach-target(RakuAST::AttachTarget $target) {
        for $target.attach-target-names -> str $name {
            my @stack := nqp::atkey($!attach-targets,$name);
            nqp::die(
              'Inconsistent attachment target stack for '
                ~ $target.HOW.name($target)
            ) unless nqp::eqaddr(nqp::pop(@stack),$target)
        }
        Nil
    }

    # Find the innermost enclosing block that `&?BLOCK` refers to: the nearest
    # pushed 'block' target that is not an inlined control-flow branch. Returns
    # Nil if there is none (for example at compilation-unit top level).
    method find-block-variable-target() {
        my @stack := nqp::atkey($!attach-targets,'block');
        if nqp::isconcrete(@stack) {
            my int $i := nqp::elems(@stack);
            while $i-- {
                my $target := nqp::atpos(@stack,$i);
                return $target unless $target.is-immediate-block-user-body;
            }
        }
        Nil
    }

    # Find the current (most recently pushed) attachment target with the
    # specified name, or return Nil if there is no target by the given name,
    # or no targets left for the given name.
    method find-attach-target(str $name, Bool :$skip-first, int :$or-compunit) {
        if nqp::isnull(my $stack := nqp::atkey($!attach-targets,$name)) {
            $or-compunit
              ?? self.find-attach-target('compunit', :$skip-first)
              !! Nil
        }
        elsif $skip-first {
            nqp::elems($stack) > 1
              ?? nqp::atpos($stack,nqp::elems($stack) - 2)
              !! $or-compunit
                ?? self.find-attach-target('compunit', :skip-first)
                !! Nil
        }
        else {
            nqp::elems($stack)
              ?? nqp::atpos($stack,-1)
              !! $or-compunit
                ?? self.find-attach-target('compunit')
                !! Nil
        }
    }

    # Makes a declarator known in the current lexical scope and the scopes
    # inside it, or with :unit in the whole compilation unit, below what a
    # use statement makes known.
    method declare-exporthow(str $declarator, Mu $how, Bool :$unit) {
        my str $key := $unit ?? '' !! nqp::objectid(self.current-scope);
        my $declarators := nqp::atkey($!exporthow,$key);
        nqp::bindkey($!exporthow,$key,$declarators := nqp::hash)
          unless nqp::isconcrete($declarators);
        nqp::bindkey($declarators,$declarator,$how);
        Nil
    }

    # The type a use statement in an active scope declared for the name,
    # nearest scope first, else the one the compilation unit declared, in a
    # one element list. The list keeps find-scope-property from skipping a
    # type object. Nil when nothing declared it.
    method resolve-exporthow(str $declarator) {
        my $declarators := $!exporthow;
        my $found := self.find-scope-property(-> $scope {
            my $known := nqp::atkey($declarators,nqp::objectid($scope));
            nqp::isconcrete($known)
              && nqp::existskey($known,$declarator)
              ?? nqp::list(nqp::atkey($known,$declarator))
              !! Nil
        });
        unless $found {
            my $unit := nqp::atkey($declarators,'');
            $found := nqp::list(nqp::atkey($unit,$declarator))
              if nqp::isconcrete($unit)
              && nqp::existskey($unit,$declarator);
        }
        $found
    }

    # Set the global package when we're starting a fresh compilation unit.
    method set-global(Mu $global) {
        nqp::die("This resolver's GLOBAL is already set")
          unless nqp::eqaddr($!global,Mu);
        nqp::bindattr(self,RakuAST::Resolver,'$!global',$global);
        Nil
    }

    method get-global() { $!global }

    method IMPL-AHEAD-OF-UNIT-WALK() { $!ahead-of-unit-walk }
    method IMPL-STRUCTURAL-WALK() { $!structural-walk }
    method IMPL-SET-AHEAD-OF-UNIT-WALK(int $ahead, int $structural) {
        nqp::bindattr_i(self,RakuAST::Resolver,'$!ahead-of-unit-walk',$ahead);
        nqp::bindattr_i(self,RakuAST::Resolver,'$!structural-walk',$structural);
        Nil
    }

    # The package stack's depth, and a pop back to a depth recorded
    # earlier, for a walk that may throw between its pushes and pops.
    method IMPL-PACKAGE-DEPTH() { nqp::elems($!packages) }
    method IMPL-UNWIND-PACKAGES(int $depth) {
        self.pop-package() while nqp::elems($!packages) > $depth;  # XXX splice?
        Nil
    }

    method export-package() { $!export-package }

    # The EXPORT package of the compilation an EVAL is nested in, if any.
    method enclosing-export-package() { $!enclosing-export-package }

    # Set the EXPORT package when we're starting a fresh compilation unit.
    method set-export-package(Mu $package) {
        nqp::die("This resolver's EXPORT is already set")
          unless nqp::eqaddr($!export-package,Mu);
        nqp::bindattr(self,RakuAST::Resolver,'$!export-package',$package);
        Nil
    }

    # Push a package, intended to be used at a point a new package is "entered"
    method push-package(RakuAST::Package $package) {
        nqp::push($!packages,$package);
        self.push-attach-target($package);
        Nil
    }

    # Obtains the current package. This is not a RakuAST::Package node, but
    # rather the type object of the package we are currently in. The walk
    # over the outer contexts ends at the first one declaring $?PACKAGE, at
    # the setting itself, or when the contexts run out, and falls back to
    # GLOBAL. A context reached by walking is a fresh object, so the
    # setting check only matches when the outer context is the setting.
    method current-package() {
        if nqp::elems($!packages) {
            nqp::atpos($!packages,-1).compile-time-value
        }
        else {
            my $current := $!outer;
            until nqp::isnull($current) || nqp::eqaddr($current,$!setting) {
                nqp::existskey($current,'$?PACKAGE')
                  ?? (return nqp::atkey($current,'$?PACKAGE'))
                  !! ($current := nqp::ctxouterskipthunks($current));
            }
            $!global
        }
    }

    # Pops a package, intended to be use at the point a package is "left"
    method pop-package() {
        my $package := nqp::pop($!packages);
        self.pop-attach-target($package);
        Nil
    }

    # Current package stack as NQP list
    method packages() {
        my $result := nqp::create(List);
        nqp::bindattr($result, List, '$!reified', $!packages);
        $result
    }

    # Name-mangle an infix operator and resolve it.
    method resolve-infix(Str $name) {
        self.resolve-lexical('&infix' ~ self.IMPL-CANONICALIZE-PAIR($name))
    }

    # Name-mangle a prefix operator and resolve it.
    method resolve-prefix(Str $name) {
        self.resolve-lexical('&prefix' ~ self.IMPL-CANONICALIZE-PAIR($name))
    }

    # Name-mangle a postfix operator and resolve it.
    method resolve-postfix(Str $name) {
        self.resolve-lexical('&postfix' ~ self.IMPL-CANONICALIZE-PAIR($name))
    }

    # Name-mangle a term and resolve it.
    method resolve-term(Str $name) {
        self.resolve-lexical('&term' ~ self.IMPL-CANONICALIZE-PAIR($name))
    }

    # Return the global package wrapped in a node
    method global-package() {
        RakuAST::VarDeclaration::Implicit::Constant.new(
          :name<GLOBAL>, :value($!global)
        )
    }

    # Why the heredoc body being parsed may not use the name. Only a resolver
    # that parses source has heredoc bodies.
    method IMPL-HEREDOC-REFUSED(Str $name) { '' }
    method IMPL-CHECK-HEREDOC-WATCHES() { Nil }
    method IMPL-HEREDOCS-AWAITING-BODY() { 0 }
    method IMPL-HEREDOC-SCOPE-CLOSED(Mu $scope) { False }

    # Resolve a RakuAST::Name, optionally adding the specified sigil to the
    # final component.
    method resolve-name(RakuAST::Name $Rname, str :$sigil) {
        my $found;
        if $Rname.is-identifier {
            my str $name := $Rname.canonicalize;
            return self.global-package if $name eq 'GLOBAL';

            # Single-part name, so look lexically.
            $name  := $sigil ~ $name if $sigil;
            $found := self.resolve-lexical($name);
            return Nil if !$found && self.IMPL-HEREDOC-REFUSED($name);
        }
        elsif !$Rname.is-empty {
            # All package name installations happen via the symbol table as
            # BEGIN-time effects, so chase it down as if it were a constant.
            $found := self.resolve-name-constant($Rname, :$sigil)
        }

        $found || self.IMPL-RESOLVE-NAME-IN-PACKAGES($Rname, :$sigil)
    }

    # Resolve a RakuAST::Name to a constant.
    method resolve-name-constant(
      RakuAST::Name  $Rname,
                str :$sigil,
               Bool :$current-scope-only
    ) {
        self.IMPL-RESOLVE-NAME-CONSTANT($Rname, :$sigil, :$current-scope-only)
          // ($current-scope-only
                || ($Rname.is-identifier
                     && self.IMPL-HEREDOC-REFUSED($sigil ~ $Rname.canonicalize)
                   )
                ?? Nil
                !! self.IMPL-RESOLVE-NAME-IN-PACKAGES($Rname, :$sigil))
    }

    # Resolve a RakuAST::Name to a constant looking only in the setting.
    method resolve-name-constant-in-setting(RakuAST::Name $Rname) {
        self.IMPL-RESOLVE-NAME-CONSTANT($Rname, :setting)
    }

    # Directly convert given name part(s) to setting type object
    method type-from-setting(*@parts) {
        self.resolve-name-constant-in-setting(
          nqp::elems(@parts) == 1
            ?? RakuAST::Name.from-identifier(nqp::atpos(@parts,0))
            !! RakuAST::Name.from-identifier-list(@parts)
        ).compile-time-value
    }

    # Helper method to create node for name in given stash
    method external-constant(Mu $stash, str $lexical-name) {
        RakuAST::Declaration::External::Constant.new(
          :$lexical-name, :compile-time-value(nqp::atkey($stash,$lexical-name))
        )
    }

    # Resolve a constant in the currently known packages, or GLOBAL
    method IMPL-RESOLVE-NAME-IN-PACKAGES($Rname, :$sigil, Bool :$partial) {
        # Try looking in the packages. The name is looked up without the
        # sigil: this loop serves bare package and type names, sigiled
        # symbols are handled by the GLOBAL walk below which applies the
        # sigil to the final name part.
        my str $name := $Rname.canonicalize;

        for $!packages {
            my $stash := self.IMPL-STASH-HASH($_.compile-time-value);
            return $partial
              ?? (nqp::atkey($stash,$name), List.new, 'global')
              !! self.external-constant($stash, $name)
              if nqp::existskey($stash,$name);
        }

        my $symbol := $!global;
        my @parts := nqp::clone($Rname.IMPL-UNWRAP-LIST($Rname.parts));
        while @parts {
            my $part := @parts.shift;
            $name    := nqp::istype($part,RakuAST::Name::Part::Simple)
              ?? $part.name
              !! '';

            # Add any sigil for last iteration
            $name := $sigil ~ $name unless @parts;

            # Lookup in the current symbol's stash
            my $next := nqp::atkey(self.IMPL-STASH-HASH($symbol), $name);
            if nqp::isnull($next) {
                if $partial && ! $symbol =:= $!global {
                    # put the symbol we failed to resolve back into the list
                    nqp::unshift(@parts, $part);
                    return ($symbol, $Rname.IMPL-WRAP-LIST(@parts), 'global');
                }
                else {
                    return Nil
                }
            }
            $symbol := $next;
        }

        nqp::eqaddr($symbol,$!global)
            ?? Nil
            !! $partial
              ?? ($symbol, List.new, 'global')
              !! RakuAST::Declaration::External::Constant.new(
                  :lexical-name($name), :compile-time-value($symbol)
              )
    }

    method IMPL-RESOLVE-NAME-CONSTANT(
      RakuAST::Name  $constant,
               Bool :$setting,
               Bool :$partial,
               Bool :$current-scope-only,
                str :$sigil
    ) {
        nqp::die('Empty name lookup not possible as a constant')
            if $constant.is-empty;
        my @parts := nqp::clone($constant.IMPL-UNWRAP-LIST($constant.parts));
        nqp::shift(@parts)
          if nqp::istype(nqp::atpos(@parts,0),RakuAST::Name::Part::EmptyEdge);

        my $root := @parts.shift;
        # Only CORE, GLOBAL and EXPORT roots get special treatment here; any
        # other root resolves as a lexical or not at all. A Nil from here is
        # not final: the code generation of an unresolved name falls back to
        # a run time lookup, which is where pseudo-package roots and symbols
        # only present in GLOBAL's stash are found, as in the legacy frontend.
        if nqp::istype($root,RakuAST::Name::Part::EmptyEdge) {
            return Nil;
        }
        elsif nqp::istype($root,RakuAST::Name::Part::Expression)
          && !$root.has-compile-time-name {
            return Nil;
        }

        # Resolve the root part.
        my $name := $root.name;
        my str $setting-rev;
        if $name eq 'CORE' {
            # bare CORE has nothing to resolve
            return Nil unless nqp::elems(@parts);

            $root := nqp::shift(@parts);
            if nqp::istype($root,RakuAST::Name::Part::EmptyEdge) {
                return Nil;
            }
            elsif nqp::istype($root,RakuAST::Name::Part::Expression)
              && !$root.has-compile-time-name {
                return Nil;
            }
            $name := $root.name;
            $setting := True;
            if nqp::chars($name) == 3 && nqp::eqat($name,'v6',0) {
                $setting-rev := $name;
                $root := nqp::shift(@parts);
                $name := $root.name;
            }
        }

        my $resolved := $name eq 'GLOBAL'
          ?? self.global-package()
          !! $name eq 'EXPORT'
            ?? RakuAST::Declaration::ResolvedConstant.new(
                 compile-time-value => $!export-package
               )
            !! $setting
              ?? self.resolve-lexical-constant-in-setting($name, :$setting-rev)
              !! self.resolve-lexical-constant($name, :$current-scope-only);
        $resolved
          ?? (my $symbol := $resolved.compile-time-value)
          !! (return Nil);

        # Other parts to resolve.
        if @parts {
            # Chase down through the packages until we find something.
            while nqp::elems(@parts) {
                my $part := @parts.shift;
                $name    := nqp::istype($part,RakuAST::Name::Part::Simple)
                  ?? $part.name
                  !! '';

                # Add any sigil for last iteration
                $name := $sigil ~ $name ~ $constant.colonpair-suffix
                  unless @parts;

                # Lookup in the current symbol's stash
                my $next := nqp::atkey(self.IMPL-STASH-HASH($symbol),$name);
                if nqp::isnull($next) {
                    if $partial {
                        # put the symbol we failed to resolve back into the list
                        nqp::unshift(@parts, $part);
                        return ($symbol, $constant.IMPL-WRAP-LIST(@parts), 'lexical');
                    }
                    else {
                        return Nil
                    }
                }
                $symbol := $next;
            }

            # Wrap it.
            $resolved := RakuAST::Declaration::ResolvedConstant.new(
              :compile-time-value($symbol)
            );
        }

        $partial
          ?? ($symbol, [], 'lexical')
          !! $resolved
    }

    # Resolve a RakuAST::Name to a constant.
    method partially-resolve-name-constant(RakuAST::Name $Rname, str :$sigil) {
        self.IMPL-RESOLVE-NAME-CONSTANT($Rname, :$sigil, :partial)
            // self.IMPL-RESOLVE-NAME-IN-PACKAGES($Rname, :$sigil, :partial)
    }

    method IMPL-STASH-HASH(Mu $pkg) {
        # A generic (an unbound role type-capture) has a null WHO, as does an
        # otherwise stash-less package. It has no members to look up, so treat
        # it as an empty stash rather than reaching into a null.
        nqp::ishash(my $hash := $pkg.WHO)
          ?? $hash
          !! nqp::isnull($hash)
            ?? nqp::hash()
            !! nqp::getattr($hash, Map, '$!storage')
    }

    # Resolves a lexical in the chain of outer contexts.
    method resolve-lexical-in-outer(Str $name, Bool :$current-scope-only) {

        # Mapping primspec to apprpriate native type
        my constant PRIMSPEC-TO-TYPE :=
          nqp::list(Mu, int, num, str, Mu, Mu, Mu, Mu, Mu, Mu, uint);

        # Look through the contexts for the name.
        my $context := $!outer;
        my int $seen-setting;
        my int $walked-past-begin-time;
        until nqp::isnull($context) {
            $seen-setting := 1 if nqp::existskey($context,'CORE-SETTING-REV');

            # found it!
            if nqp::existskey($context,$name) {
                my $primspec := nqp::lexprimspec($context,$name);
                # A native holds no object. A null value says so, where an
                # unset one would read as the NQPMu type object.
                if $primspec {
                    # Compiled code reaches a native only along its own outer
                    # chain, which leads from the frame of a begin-time effect
                    # to the setting rather than here.
                    return Nil if $walked-past-begin-time;
                    return RakuAST::Declaration::External.new(
                      :lexical-name($name),
                      :native-type(nqp::atpos(PRIMSPEC-TO-TYPE,$primspec)),
                      :maybe-compile-time-value(nqp::null())
                    );
                }

                # Non-native things in the setting are assumed constant
                elsif $seen-setting {
                    return RakuAST::Declaration::External::Setting.new(
                      :lexical-name($name),
                      :compile-time-value(nqp::atkey($context, $name))
                    );
                }

                else {
                    return RakuAST::Declaration::External.new(
                      :lexical-name($name),
                      :maybe-compile-time-value(nqp::atkey($context, $name))
                    );
                }
            }

            # not found, and requested to only look in this scope
            elsif $current-scope-only {
                return Nil;
            }

            my $jump := self.IMPL-BEGIN-TIME-JUMP($context);
            if nqp::isnull($jump) {
                $context := nqp::ctxouter($context);
            }
            else {
                $walked-past-begin-time := 1;
                $context := $jump;
            }
        }

        # Nothing found.
        Nil
    }

    # Helper method for grammar / actions to quickly access any type from
    # the setting.
    method setting-constant(*@name) {
        nqp::isconcrete(
          my $resolved := self.resolve-name-constant-in-setting(
              RakuAST::Name.from-identifier-list(@name)
            )
        ) ?? $resolved.compile-time-value
          !! $resolved
    }

    # Helper method to resolve a lexical in given context. The declaration
    # must have a compile-time value.
    method resolve-lexical-constant-in-context(Mu $context, Str $name) {
        until nqp::isnull($context) {
            nqp::existskey($context, $name)
              ?? (return self.external-constant($context, $name))
              !! ($context := self.IMPL-OUTER-OF($context));
        }
        Nil
    }

    # Past the frame a begin-time effect of an enclosing compilation runs in,
    # a lexical lookup goes on in the context the compilation is compiled in
    # rather than the setting. Null for any other frame.
    method IMPL-BEGIN-TIME-JUMP(Mu $context) {
        if nqp::isconcrete($!begin-time-outers)
          && nqp::existskey($context, '!BEGIN_TIME_MARKER') {
            my $marker := nqp::atkey($context, '!BEGIN_TIME_MARKER');
            for $!begin-time-outers {
                return nqp::atpos($_,1)
                  if nqp::eqaddr(nqp::atpos($_,0),$marker);
            }
        }
        nqp::null()
    }

    # The context to walk to from the given one when looking for a lexical.
    method IMPL-OUTER-OF(Mu $context) {
        nqp::ifnull(
          self.IMPL-BEGIN-TIME-JUMP($context),
          nqp::ctxouter($context)
        )
    }

    method outer-context() { $!outer }

    method IMPL-BEGIN-TIME-OUTERS() {
        nqp::isconcrete($!begin-time-outers) ?? $!begin-time-outers !! []
    }

    # Resolves a lexical using the outer contexts. The declaration must have a
    # compile-time value.
    method resolve-lexical-constant-in-outer(Str $name) {
        self.resolve-lexical-constant-in-context($!outer, $name)
    }

    # Resolves a lexical of the outer contexts to a constant, for an indirect
    # lookup at BEGIN time. A native holds no object and one not yet bound
    # holds nothing, so neither is found.
    method IMPL-BEGIN-TIME-CONSTANT-IN-OUTER(Str $name) {
        my $found := self.resolve-lexical-in-outer($name);
        nqp::istype($found, RakuAST::CompileTimeValue)
          ?? $found
          !! nqp::isconcrete($found)
               && nqp::not_i(nqp::isnull($found.maybe-compile-time-value))
            ?? RakuAST::Declaration::External::Constant.new(
                 :lexical-name($name),
                 :compile-time-value($found.maybe-compile-time-value))
            !! Nil
    }

    # Resolves a lexical using the outer contexts. The declaration must have a
    # compile-time value.
    method resolve-lexical-constant-in-setting(Str $name, str :$setting-rev) {
        if $setting-rev {
            my str $rev := nqp::substr($setting-rev, 2, 1);
            my $setting := $!setting;
            until nqp::isnull($setting) {
                nqp::existskey(nqp::ctxlexpad($setting),'CORE-SETTING-REV')
                  && nqp::atkey(
                       nqp::ctxlexpad($setting),'CORE-SETTING-REV'
                     ) eq $rev
                  ?? (return self.external-constant($setting, $name))
                  !! ($setting := nqp::ctxouter($setting));
            }
            nqp::die("Could not find setting revision $setting-rev trying to look up $name");
        }
        else {
            $!setting
              ?? self.resolve-lexical-constant-in-context($!setting, $name)
              !! self.resolve-lexical-constant($name) # Compiling CORE.setting
        }
    }

    method IMPL-SETTING-FROM-CONTEXT(Mu $context) {
        until nqp::isnull($context) {
            nqp::existskey(nqp::ctxlexpad($context),'CORE-SETTING-REV')
              ?? (return $context)
              !! ($context := nqp::ctxouterskipthunks($context));
        }
        Nil
    }

    # Helper method to handle proper embedding of a name in the
    # appropriat pointy brackets, with a colon prefixed, to be used
    # in naming prefix / infix / postfix / terms.
    method IMPL-CANONICALIZE-PAIR(Str $v) {
        if $v ~~ /<[ < > ]>/ && !($v ~~ /<[ « » $ \\ " ' ]>/) {
            ':«' ~ $v ~ '»'
        }
        else {
            my $new := '';
            my int $i;
            my int $e := nqp::chars($v);
            while $i < $e {
                my $ch := nqp::substr($v,$i,1);
                $new := $new ~ '\\' if $ch eq '<' || $ch eq '>';
                $new := $new ~ $ch;
                ++$i;
            }
            ':<' ~ $new ~ '>';
        }
    }

    # Check if an identifier is a known type.
    method is-identifier-type(Str $identifier) {
        # Can optimize this later to avoid the throwaway name creation
        self.is-name-type(RakuAST::Name.from-identifier($identifier))
    }

    # Check if a name is a known type.
    method is-name-type(RakuAST::Name $Rname) {
        # An indirect lookup is a term, not a type name, even when its
        # constant string names a known type: the symbol is looked up at
        # run time.
        return False if $Rname.is-indirect-lookup;

        my $constant := self.resolve-name($Rname);
        my $meta-object := nqp::istype($constant,RakuAST::CompileTimeValue)
          ?? $constant.compile-time-value
          # A lexical from the outer context of an EVAL or REPL line is not
          # assumed constant, so check the value it holds now.
          !! nqp::istype($constant,RakuAST::Declaration::External)
            ?? $constant.maybe-compile-time-value
            !! nqp::null;

        # Did the name resolve and is it a type object
        nqp::not_i(
          nqp::isnull($meta-object) || nqp::isconcrete_nd($meta-object)
        )
    }

    # Check if a name resolves to a lexical from the outer context of an
    # EVAL or REPL line, which is not assumed constant.
    method is-name-outer-lexical(RakuAST::Name $Rname) {
        my $found := self.resolve-name($Rname);
        nqp::istype($found, RakuAST::Declaration::External)
          && !nqp::istype($found, RakuAST::CompileTimeValue)
    }

    # Check if an identifier is known (declared) at all.
    method is-identifier-known(Str $identifier, :$exact) {
        nqp::isconcrete(self.resolve-lexical($identifier))
          ?? 1
          !! $exact
            ?? 0
            !! nqp::isconcrete(self.resolve-lexical('&' ~ $identifier))
    }

    # Check if a name is known (declared) at all.
    method is-name-known(RakuAST::Name $Rname --> Bool) {
        $Rname.is-pseudo-package
          || nqp::isconcrete(self.resolve-name($Rname.base-name))
    }

    # Build an exception object for a check-time exception.
    method build-exception(Str $type-name, *%opts) {
        my $name := RakuAST::Name.from-identifier-list(
          nqp::split('::', $type-name)
        );
        my $type-res  := self.resolve-name-constant-in-setting($name);
        my $XComp-res := self.resolve-name-constant-in-setting(
          RakuAST::Name.from-identifier-parts('X', 'Comp')
        );

        if $type-res && $XComp-res {
            # Successfully resolved. Maka sure it is an X::Comp.
            my $type  := $type-res.compile-time-value;
            my $XComp := $XComp-res.compile-time-value;

            # During CORE.setting compilation, the resolved type may be a
            # forward-declared stub that isn't composed yet. Mixing X::Comp
            # into an uncomposed type would fail, so bail out to the
            # BOOTException fallback below.
            if nqp::can($type.HOW,'is_composed')
              && $type.HOW.is_composed($type)
              && (nqp::not_i(nqp::can($type.HOW,'repr_composed'))
                   || $type.HOW.repr_composed($type)
                 ) {
                $type := $type.HOW.mixin($type, $XComp)
                  unless nqp::istype($type,$XComp);

                # Ensure that the options are Raku types.
                for %opts -> $p {
                    if nqp::islist($p.value) {
                        my @a := [];
                        for $p.value {
                            nqp::push(@a,nqp::hllizefor($_, 'Raku'));
                        }
                        nqp::bindkey(%opts,$p.key,nqp::hllizefor(@a, 'Raku'));
                    }
                    else {
                        nqp::bindkey(
                          %opts,$p.key,nqp::hllizefor($p.value,'Raku')
                        );
                    }
                }

                # Construct the exception object and return it.
                nqp::bindkey(%opts,'is-compile-time',True);
                return $type.new(|%opts);
            }
        }

        # Could not find or use exception type, so build a fake
        # (typically happens during CORE.setting compilation).
        RakuAST::BOOTException.new($type-name, %opts);
    }

    method convert-exception(Mu $ex) {
        my $Exception := self.resolve-name-constant-in-setting(
          RakuAST::Name.from-identifier('Exception')
        );
        nqp::rethrow($ex) unless $Exception;

        unless nqp::istype($ex, $Exception.compile-time-value) {
            my $coercer := self.resolve-name-constant-in-setting(
              RakuAST::Name.from-identifier('&COMP_EXCEPTION')
            );
            $coercer
              ?? ($ex := $coercer.compile-time-value()($ex))
              !! nqp::rethrow($ex);
        }

        unless nqp::can($ex,'SET_FILE_LINE') {
            try {
                my $XComp := self.resolve-name-constant-in-setting(
                  RakuAST::Name.from-identifier-parts('X', 'Comp')
                );
                $ex.HOW.mixin(
                  $ex, $XComp.compile-time-value
                ).BUILD_LEAST_DERIVED(nqp::hash);
            }
        }
        $ex
    }

    method convert-begin-time-exception(Mu $ex) {
        $ex := self.convert-exception($ex);

        my $xcbt := self.resolve-name(
          RakuAST::Name.from-identifier-parts('X', 'Comp', 'BeginTime')
        );
        $xcbt
          ?? $xcbt.compile-time-value.new(
               :exception($ex),
               :use-case('evaluating a BEGIN')
             )
          !! $ex
    }

    # Add a node to the list of those with check-time problems.
    method add-node-with-check-time-problems(RakuAST::CheckTime $node) {
        my @nodes := $!nodes-with-check-time-problems
          // nqp::bindattr(self,RakuAST::Resolver,
               '$!nodes-with-check-time-problems',[]
             );

        # A node's sorries and worries are gathered once per entry, so a node
        # more than one check reaches is listed once.
        for @nodes {
            return Nil if nqp::eqaddr($_,$node);
        }
        nqp::push(@nodes,$node);
        Nil
    }

    # Add a node to the list of those unresolved at check time.
    method add-node-unresolved-after-check-time(RakuAST::Lookup $node) {
        my @nodes := $!nodes-unresolved-after-check-time
          // nqp::bindattr(self,RakuAST::Resolver,
               '$!nodes-unresolved-after-check-time',[]
             );
        nqp::push(@nodes,$node);
        Nil
    }

    method have-check-time-problems() {
        $!nodes-with-check-time-problems || $!nodes-unresolved-after-check-time
    }

    # Produce an exception with any compile-time errors, optionally using the
    # specified one as a the main "panic" exception. Incorporates any sorries
    # and worries from check time, and also those registered by specific
    # resolvers (for example, the compiler resolver may also add syntax level
    # problems). If there are no problems, produces Nil.
    method produce-compilation-exception(Any :$panic) {
        my $sorries := self.all-sorries;
        my $worries := self.all-worries;
        my int $num-sorries := nqp::elems(RakuAST::Node.IMPL-UNWRAP-LIST($sorries));
        my int $num-worries := nqp::elems(RakuAST::Node.IMPL-UNWRAP-LIST($worries));

        if $num-sorries > 1 {
            my $XPackageStubbed := self.resolve-name-constant-in-setting(
              RakuAST::Name.from-identifier-parts('X', 'Package', 'Stubbed')
            );

            if $XPackageStubbed {
                $XPackageStubbed := $XPackageStubbed.compile-time-value;
                my @stubbed;
                my @others;
                for RakuAST::Node.IMPL-UNWRAP-LIST($sorries) {
                    nqp::push(nqp::istype($_,$XPackageStubbed)
                      ?? @stubbed
                      !! @others,
                      $_
                    );
                }
                if nqp::elems(@stubbed) {
                    my $stubbed := nqp::shift(@stubbed);
                    while nqp::elems(@stubbed) {
                        $stubbed.packages.append(nqp::shift(@stubbed).packages);
                    }
                    nqp::push(@others,$stubbed);
                }
                $sorries     := RakuAST::Node.IMPL-WRAP-LIST(@others);
                $num-sorries := nqp::elems(@others);
            }
        }

        if $panic && nqp::not_i($num-sorries) && nqp::not_i($num-worries) {
            # There's just the panic, so return it without an enclosing group.
            $panic
        }
        elsif !$panic && $num-sorries == 1 && nqp::not_i($num-worries) {
            # Only one sorry and no worries, so no need to wrap that either.
            RakuAST::Node.IMPL-UNWRAP-LIST($sorries)[0];
        }
        elsif $num-sorries || $num-worries {
            # Resolve the group exception type.
            my $XCompGroup-res := self.resolve-name-constant-in-setting(
              RakuAST::Name.from-identifier-parts('X', 'Comp', 'Group')
            );
            if $XCompGroup-res {
                my $XCompGroup := $XCompGroup-res.compile-time-value;
                $panic := nqp::pop(RakuAST::Node.IMPL-UNWRAP-LIST($sorries))
                  if !$panic && $num-sorries;

                $panic
                  ?? $XCompGroup.new(:$panic, :$sorries, :$worries)
                  !! $XCompGroup.new(         :$sorries, :$worries)
            }
            # Fallback if missing group.
            else {
                $panic || RakuAST::Node.IMPL-UNWRAP-LIST($sorries)[0]
            }
        }
        else {
            Nil
        }
    }

    # Returns True if there are any compilation errors (worries don't count).
    method has-compilation-errors() {
        nqp::elems(RakuAST::Node.IMPL-UNWRAP-LIST(self.all-sorries))
    }

    # Build exception with given resolver and args, and add as a sorry
    method build-add-sorry($resolver, Str $type-name, *%opts) {
        self.add-sorry(
          $resolver.build-exception($type-name, |%opts)
        )
    }

    # Add a sorry check-time problem produced by the compiler.
    method add-sorry(Any $exception) {
        nqp::push($!sorries,$exception);
        Nil
    }
    method has-sorries(--> Bool) { nqp::elems($!sorries) }

    # Build exception with given resolver and args, and add as a rwsorry
    method build-add-worry($resolver, Str $type-name, *%opts) {
        self.add-worry(
          $resolver.build-exception($type-name, |%opts)
        )
    }

    # Add a worry check-time problem produced by the compiler.
    method add-worry(Any $exception) {
        my $worries := self.find-scope-property(
          -> $scope { $scope.tell-worries }
        );
        nqp::push($!worries,$exception)
          if nqp::not_i(nqp::isconcrete($worries))
          || $worries;
        Nil
    }
    method has-worries(--> Bool) { nqp::elems($!worries) }

    # Panic with the specified exception. This immediately throws it,
    # incorporating any sorries and worries.
    method panic(Any $exception) {
        self.produce-compilation-exception(:panic($exception)).throw
    }

    # Gathers the sorries of check time, the unresolved symbols and add-sorry.
    method all-sorries() {
        my @sorries;
        if $!nodes-with-check-time-problems {
            for $!nodes-with-check-time-problems -> $node {
                for $node.IMPL-UNWRAP-LIST($node.sorries) {
                    @sorries.push($_);
                }
            }
        }
        for RakuAST::Node.IMPL-UNWRAP-LIST(self.unresolved-symbol-exceptions) {
            @sorries.push($_);
        }
        for $!sorries {
            @sorries.push($_);
        }
        RakuAST::Node.IMPL-WRAP-LIST(@sorries)
    }

    # Gathers the worries of check time and add-worry.
    method all-worries() {
        my @worries;
        if $!nodes-with-check-time-problems {
            for $!nodes-with-check-time-problems -> $node {
                for $node.IMPL-UNWRAP-LIST($node.worries) {
                    @worries.push($_);
                }
            }
        }
        for $!worries {
            @worries.push($_);
        }
        RakuAST::Node.IMPL-WRAP-LIST(@worries)
    }

    # Form an undeclared symbols exception for all undeclared routines and
    # types, along with any other unresolved symbol exceptions.
    method unresolved-symbol-exceptions() {
        my %types;
        my %routines;
        my @exceptions;
        my $filename := nqp::null;
        if $!nodes-unresolved-after-check-time {
            for $!nodes-unresolved-after-check-time -> $node {
                if nqp::isnull($filename) {
                    $filename := $node.origin
                      ?? $node.origin.source.original-file
                      !! '<unknown file>';
                }
                my $problem := $node.undeclared-symbol-details;
                $problem.IMPL-REPORT($node, %types, %routines, @exceptions)
                  if $problem;
            }
        }

        if %routines || %types {
            my %routine-suggestion;
            my %type-suggestion;
            my %post-types;
            for %routines {
                my str $name := $_.key;
                # no sigil or &
                if nqp::eqat($name,'&',0) || $name ge 'a' {
                    nqp::bindkey(
                      %routine-suggestion,
                      $name,
                      self.suggest-routines($name)
                    );
                }
                else { # Unknown types may get parsed as routine names
                    nqp::bindkey(
                      %type-suggestion,
                      $name,
                      self.suggest-typename($name)
                    );
                }

                my $constant := self.resolve-name(
                  RakuAST::Name.from-identifier($name)
                );
                if nqp::istype($constant,RakuAST::CompileTimeValue) {
                    # Name resolves, but is it an instance or a type object?
                    my $meta-object := $constant.compile-time-value;
                    unless nqp::isnull($meta-object)
                      || nqp::isconcrete_nd($meta-object) {
                        nqp::bindkey(%post-types,$name,[])
                          unless nqp::existskey(%post-types,$name);
                        nqp::push(
                          nqp::atkey(%post-types,$name),
                          $constant.origin ?? $constant.origin.from !! -1
                        );
                    }
                }
            }
            for %types {
                my str $name := $_.key;
                nqp::bindkey(
                  %type-suggestion,
                  $name,
                  self.suggest-typename($name)
                );
            }

            if nqp::not_i(nqp::elems(%routines))
              && nqp::elems(%types) == 1
              && nqp::not_i(nqp::elems(%post-types)) {
                for %types {
                    @exceptions.push(
                      self.build-exception('X::Undeclared',
                        :$filename,
                        :what<Type>,
                        :suggestions(nqp::hllizefor(%type-suggestion,'Raku')),
                        :symbol($_.key)
                      )
                    );
                }
            }
            else {
                @exceptions.push(
                  self.build-exception('X::Undeclared::Symbols',
                    :$filename,
                    :routine_suggestion(
                      nqp::hllizefor(%routine-suggestion,'Raku')
                    ),
                    :type_suggestion(nqp::hllizefor(%type-suggestion,'Raku')),
                    :unk_types(nqp::hllizefor(%types,'Raku')),
                    :unk_routines(nqp::hllizefor(%routines,'Raku')),
                    :post_types(nqp::hllizefor(%post-types,'Raku'))
                  )
                );
            }
        }
        RakuAST::Node.IMPL-WRAP-LIST(@exceptions)
    }

    # this levenshtein implementation is used to suggest good alternatives
    # when deriving from an unknown/typo'd class.
    method levenshtein($a, $b) {
        my %memo;
        my int $alen := nqp::chars($a);
        my int $blen := nqp::chars($b);

        return 0 if $alen == 0 || $blen == 0;

        my sub changecost(str $ac, str $bc) {
            my sub issigil($_) { nqp::index('$@%&|', $_) != -1 }

            $ac eq $bc
              ?? 0
              !! nqp::fc($ac) eq nqp::fc($bc)
                ?? 0.1
                !! issigil($ac) && issigil($bc)
                  ?? 0.5
                  !! 1
        }

        my sub levenshtein_impl(int $apos, int $bpos, num $estimate) {
            my $key := "$apos:$bpos";

            return %memo{$key} if nqp::existskey(%memo, $key);

            # if either cursor reached the end of the respective string,
            # the result is the remaining length of the other string.
            my sub check(int $pos1, int $len1, int $pos2, int $len2) {
                $pos2 == $len2 ?? $len1 - $pos1 !! -1
            }

            my int $check := check($apos, $alen, $bpos, $blen);
            return $check unless $check == -1;
            $check := check($bpos, $blen, $apos, $alen);
            return $check unless $check == -1;

            my str $achar := nqp::substr($a, $apos, 1);
            my str $bchar := nqp::substr($b, $bpos, 1);

            my num $cost := changecost($achar, $bchar);

            # hyphens and underscores cost half when adding/deleting.
            my num $addcost := 1;
            $addcost := 0.5 if $bchar eq "-" || $bchar eq "_";

            my num $delcost := 1;
            $delcost := 0.5 if $achar eq "-" || $achar eq "_";

            my num $ca := nqp::add_n(levenshtein_impl($apos+1, $bpos,   nqp::add_n($estimate, $delcost)), $delcost); # what if we remove the current letter from A?
            my num $cb := nqp::add_n(levenshtein_impl($apos,   $bpos+1, nqp::add_n($estimate, $addcost)), $addcost); # what if we add the current letter from B?
            my num $cc := nqp::add_n(levenshtein_impl($apos+1, $bpos+1, nqp::add_n($estimate, $cost)), $cost); # what if we change/keep the current letter?

            # the result is the shortest of the three sub-tasks
            my num $distance;
            $distance := $ca if nqp::isle_n($ca, $cb) && nqp::isle_n($ca, $cc);
            $distance := $cb if nqp::isle_n($cb, $ca) && nqp::isle_n($cb, $cc);
            $distance := $cc if nqp::isle_n($cc, $ca) && nqp::isle_n($cc, $cb);

            # switching two letters costs only 1 instead of 2.
            if $apos + 1 <= $alen && $bpos + 1 <= $blen &&
               nqp::eqat($a, $bchar, $apos + 1) && nqp::eqat($b, $achar, $bpos + 1) {
                my num $cd := nqp::add_n(levenshtein_impl($apos+2, $bpos+2, nqp::add_n($estimate, 1)), 1);
                $distance := $cd if nqp::islt_n($cd, $distance);
            }

            %memo{$key} := $distance;
        }

        return levenshtein_impl(0, 0, 0e0);
    }

    method make_levenshtein_evaluator($orig_name, @candidates) {
        my int $find-count;
        my int $try-count;
        my &inner := my sub ($name) {
            # difference in length is a good lower bound.
            ++$try-count;
            return 0 if $find-count > 20 || $try-count > 1000;
            my $parlen := nqp::chars($orig_name);
            my $lendiff := nqp::chars($name) - $parlen;
            $lendiff := -$lendiff if $lendiff < 0;
            return 1 if nqp::isge_n($lendiff, nqp::mul_n($parlen, 0.3));

            my num $dist := nqp::div_n(self.levenshtein($orig_name, $name), $parlen);
            my $target := -1;
            $target := @candidates[0] if nqp::isle_n($dist, 0.1);
            $target := @candidates[1] if nqp::islt_n(0.1, $dist) && nqp::isle_n($dist, 0.2);
            $target := @candidates[2] if nqp::islt_n(0.2, $dist) && nqp::isle_n($dist, 0.35);
            if $target != -1 {
                my $name-str := nqp::box_s($name, Str);
                nqp::push($target, $name-str);
                ++$find-count;
            }
            1;
        }
        return &inner;
    }

    method levenshtein_candidate_heuristic(@candidates, $target) {
        # only take a few suggestions
        my $to-add := 5;
        for @candidates[0] {
            $target.push($_) if $to-add > 0;
            $to-add := $to-add - 1;
        }
        $to-add := $to-add - 1 if +@candidates[0] > 0;
        for @candidates[1] {
            $target.push($_) if $to-add > 0;
            $to-add := $to-add - 1;
        }
        $to-add := $to-add - 2 if +@candidates[1] > 0;
        for @candidates[2] {
            $target.push($_) if $to-add > 0;
            $to-add := $to-add - 1;
        }
    }

    method suggest-lexicals(Str $name) {
        my @suggestions;
        my @candidates := [[], [], []];
        my &inner-evaluator :=
          self.make_levenshtein_evaluator($name, @candidates);
        my %seen := nqp::hash($name,1);

        self.walk-scopes(%seen, &inner-evaluator);

        self.levenshtein_candidate_heuristic(@candidates, @suggestions);
        @suggestions
    }

    method suggest-routines(Str $name) {
        unless (my str $sigil := nqp::substr($name,0,1)) eq '&' {
            $sigil := '';
            $name  := '&' ~ $name;
        }

        my @suggestions;
        my @candidates := [[], [], []];
        my &inner-evaluator :=
          self.make_levenshtein_evaluator($name, @candidates);
        my %seen := nqp::hash($name,1);

        # RT 126264
        # Since there's no programmatic way to get a list of all phasers
        # applicable to the current scope, just check against this list
        # of all of them that aren't already the names of routines
        for <&BEGIN &CHECK &INIT &ENTER &LEAVE &KEEP &UNDO &PRE &POST &CATCH &CONTROL> -> $phaser {
            &inner-evaluator($phaser);
        }

        self.walk-scopes(%seen, &inner-evaluator);

        self.levenshtein_candidate_heuristic(@candidates, @suggestions);

        unless $sigil {
            my @no_sigils;  # can't do in-place $_ alteration
            for @suggestions {
                my str $name := nqp::eqat($_,'&',0) ?? nqp::substr($_,1) !! $_;
                nqp::push(@no_sigils,$name) if $name;
            }
            @suggestions := @no_sigils;
        }
        if $name eq '&length' {
            @suggestions.push: $sigil ~ 'elems';
            @suggestions.push: $sigil ~ 'chars';
            @suggestions.push: $sigil ~ 'codes';
        }
        elsif $name eq '&bytes' {
            @suggestions.push: '.encode($encoding).bytes';
        }
        elsif $name eq '&break' {
            @suggestions.push: 'last';
        }
        elsif $name eq '&skip' {
            @suggestions.push: 'next';
        }
        elsif $name eq '&continue' {
            @suggestions.push: 'NEXT';
            @suggestions.push: 'proceed';
            @suggestions.push: 'succeed';
        }
        @suggestions
    }

    method suggest-typename(Str $name) {
        # Set up lookup for newbie type errors in typenames
        my constant NEWBIES := nqp::hash(
          'Integer',   ('Int',),
          'integer',   ('Int','int'),
          'Float',     ('Num',),
          'float',     ('Num','num'),
          'Number',    ('Num',),
          'number',    ('Num','num'),
          'String',    ('Str',),
          'string',    ('Str','str'),
        );

        my %seen := nqp::hash($name,1);
        my @candidates := [[], [], []];
        my &inner-evaluator :=
          self.make_levenshtein_evaluator($name, @candidates);
        my @suggestions;

        if (my @alternates := nqp::atkey(NEWBIES,$name)) {
            for @alternates {
                nqp::push(@suggestions,$_);  # XXX splice?
            }
        }

        my &evaluator := -> $name {
            my constant NO-INNER := nqp::hash(
              '$', 0, '%', 0, '@', 0, '&', 0, ':', 0
            );

            # only care about type objects
            &inner-evaluator($name)
              unless nqp::existskey(NO-INNER,nqp::substr($name,0,1));
        }
        self.walk-scopes(%seen, &evaluator);

        self.levenshtein_candidate_heuristic(@candidates, @suggestions);

        @suggestions
    }

    # Walk the lexicals of the outer context chain. Subclasses that model
    # compile-time scopes extend this with those scopes' declarations.
    method walk-scopes(Hash $seen, Code $inner-evaluator) {
        my $ctx := $!outer;
        until nqp::isnull($ctx) {
            for $ctx -> $name {
                unless nqp::existskey($seen, $name) {
                    nqp::bindkey($seen,$name,1);
                    $inner-evaluator($name);
                }
            }
            $ctx := self.IMPL-OUTER-OF($ctx);
        }
    }
}

#-------------------------------------------------------------------------------
# The EVAL resolver is used when we are given an AST as a whole, and visit it
# to perform resolutions. We expect a context and GLOBAL to be provided in this
# mode.
class RakuAST::Resolver::EVAL
  is RakuAST::Resolver
{
    # The stack of scopes we are in (an array of RakuAST::LexicalScope).
    has Mu $!scopes;

    method new(Mu :$global!, Mu :$context!, Mu :$setting, Mu :$outer-resolver) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Resolver,'$!outer',$context);
        nqp::bindattr($obj,RakuAST::Resolver,'$!setting',nqp::defined($setting)
          ?? $setting
          !! self.IMPL-SETTING-FROM-CONTEXT($context)
        );
        nqp::bindattr($obj,RakuAST::Resolver,'$!global',$global);
        nqp::bindattr($obj,RakuAST::Resolver,'$!attach-targets',nqp::hash);
        nqp::bindattr($obj,RakuAST::Resolver,
          '$!our-package-decl-map',nqp::hash
        );
        nqp::bindattr($obj,RakuAST::Resolver,
          '$!compunit-role-groups', nqp::hash
        );
        nqp::bindattr($obj,RakuAST::Resolver,'$!sorries',[]);
        nqp::bindattr($obj,RakuAST::Resolver,'$!worries',[]);
        nqp::bindattr($obj,RakuAST::Resolver,'$!exporthow',nqp::hash);

        my $cur-package := $obj.resolve-lexical-constant-in-outer('$?PACKAGE');
        nqp::bindattr($obj,RakuAST::Resolver,'$!packages',
            $cur-package
              ?? [$cur-package]
              !! nqp::isconcrete($outer-resolver)
                ?? nqp::clone(
                    nqp::getattr($outer-resolver,RakuAST::Resolver,'$!packages')
                   )
                !! []
        );

        nqp::bindattr($obj,RakuAST::Resolver::EVAL,'$!scopes',[]);
        $obj
    }

    # Return a clone, with a clone of all scopes
    method clone() {
        my $clone := nqp::findmethod(RakuAST::Resolver,'clone')(self);
        nqp::bindattr($clone,RakuAST::Resolver::EVAL,
          '$!scopes', nqp::clone($!scopes)
        );
        $clone
    }

    method IMPL-SCOPES() { $!scopes }
    method IMPL-PACKAGE-BODY-AROUND(Str $name) {
        self.IMPL-PACKAGE-BODY-AROUND-IN($!scopes, $name, 0)
    }

    method walk-scopes(Hash $seen, Code $inner-evaluator) {
        # Walk active scopes, most nested first.
        my @scopes := $!scopes;
        my int $i := nqp::elems(@scopes);
        while $i-- {
            for nqp::atpos(@scopes,$i).lexical-declarations {
                my str $name := $_.lexical-name;
                unless nqp::existskey($seen,$name)
                  || nqp::atpos(@scopes,$i).IMPL-HIDES-META-NAME($name) {
                    nqp::bindkey($seen,$name,0);
                    $inner-evaluator($name);
                }
            }
        }

        nqp::findmethod(RakuAST::Resolver,'walk-scopes')(
          self, $seen, $inner-evaluator
        );
    }

    # Pushes an active lexical scope to be considered in lookup.
    method push-scope(RakuAST::LexicalScope $scope) {
        $!scopes.push($scope);
        self.push-attach-target($scope)
          if nqp::istype($scope,RakuAST::AttachTarget);
        Nil
    }

    # Gets the current RakuAST::LexicalScope we are in during resolution.
    method current-scope() { nqp::atpos($!scopes,-1) }
    method outer-scope()   { nqp::atpos($!scopes,nqp::elems($!scopes) - 2) }

    # Pops the top active lexical scope.
    method pop-scope() {
        my $scope := $!scopes.pop;
        self.pop-attach-target($scope)
          if nqp::istype($scope,RakuAST::AttachTarget);
        Nil
    }

    # Walks scopes from inner to outer and returns the first concrete value
    # returned from the evaluator.
    method find-scope-property(Code $evaluator) {
        # Walk active scopes, most nested first.
        my @scopes := $!scopes;
        my $res    := Nil;
        my int $i  := nqp::elems(@scopes);
        nqp::until(  # XXX do we really skip the outermost intentionally?
          $i-- == 0 || nqp::isconcrete(
            $res := $evaluator(nqp::atpos(@scopes,$i))
          ),
          nqp::null
        );
        $res
    }

    # Whether the nearest active scope declaring the name is the outermost
    # one and declares it as the given declaration. A routine's own scope
    # finding the routine itself is skipped, since that lookup runs in the
    # enclosing frame.
    method IMPL-DECLARED-ONLY-IN-OUTERMOST-SCOPE(Str $name, Mu $decl) {
        my @scopes := $!scopes;
        my int $i := nqp::elems(@scopes);
        while $i-- {
            my $found := @scopes[$i].find-lexical($name);
            return nqp::eqaddr(@scopes[$i], @scopes[0]) && nqp::eqaddr($found, $decl) ?? 1 !! 0
                if nqp::isconcrete($found)
                && !(nqp::eqaddr($found, $decl) && nqp::eqaddr(@scopes[$i], $decl));
        }
        0
    }

    method IMPL-SCOPE-DEPTH() { nqp::elems($!scopes) }
    method IMPL-UNWIND-SCOPES(int $depth) {
        self.pop-scope() while nqp::elems($!scopes) > $depth;
        Nil
    }

    # Resolves a lexical to its declaration. The declaration need not have a
    # compile-time value.
    method resolve-lexical(Str $name, Bool :$current-scope-only) {
        my @scopes := $!scopes;

        # If it's in the current scope only, just look at the top one, if any
        if $current-scope-only {
            nqp::elems(@scopes)
              ?? @scopes[nqp::elems(@scopes) - 1].find-lexical($name)
              !! Nil;
        }

        # No need to look further
        elsif $name eq 'GLOBAL' {
            self.global-package;
        }

        # Walk active scopes, most nested first.
        else {
            my int $i := nqp::elems(@scopes);
            my $found;

            nqp::until(
              nqp::not_i($i) || nqp::isconcrete(
                $found := @scopes[--$i].find-lexical($name)
              ),
              nqp::null
            );

            # Found it
            if nqp::isconcrete($found) {
                $found
            }

            # Fallback: try the captured outer context, and if that doesn't
            # reach the setting (e.g. EVAL from inside a BEGIN block whose
            # outer chain isn't yet linked to CORE), walk $!setting directly.
            elsif nqp::isconcrete($found := self.resolve-lexical-in-outer($name)) {
                $found
            }
            else {
                my $setting := nqp::getattr(self, RakuAST::Resolver, '$!setting');
                nqp::isconcrete($setting)
                  ?? self.IMPL-RESOLVE-LEXICAL-IN-SETTING($setting, $name)
                  !! Nil
            }
        }
    }

    # Walk a given setting context for $name, returning an External::Setting
    # on a hit. Setting-only walk: no native/primspec handling, since callers
    # pass a real setting context. Mirrors the setting branch of
    # resolve-lexical-in-outer on the base class.
    method IMPL-RESOLVE-LEXICAL-IN-SETTING(Mu $setting, Str $name) {
        my $context := $setting;
        until nqp::isnull($context) {
            if nqp::existskey($context, $name) {
                return RakuAST::Declaration::External::Setting.new(
                  :lexical-name($name),
                  :compile-time-value(nqp::atkey($context, $name))
                );
            }
            $context := nqp::ctxouter($context);
        }
        Nil
    }

    # Resolves a name to the lexical constant it refers to in the
    # enclosing scope, consulting only the compilation unit's own
    # scopes. The innermost scope is not searched. Neither the outer
    # context nor the setting is consulted. This finds the declaration
    # that a same-named declaration in the current scope shadows.
    method resolve-shadowed-lexical-constant-in-scopes(Str $name) {
        if $name eq 'GLOBAL' {
            self.global-package;
        }
        else {
            my @scopes := $!scopes;
            my int $i  := nqp::elems(@scopes);
            if $i > 1 {
                $i := $i - 1;
                while $i-- {
                    my $found := nqp::atpos(@scopes,$i).find-lexical($name);
                    if nqp::isconcrete($found) {
                        return nqp::istype($found,RakuAST::CompileTimeValue)
                          ?? $found
                          !! Nil;
                    }
                }
            }
            Nil
        }
    }

    # Resolves a name to the lexical constant it refers to in the
    # enclosing scope: the innermost scope is not searched. This finds
    # the declaration that a same-named declaration in the current
    # scope shadows. The fallback chain matches resolve-lexical-constant
    # below.
    method resolve-shadowed-lexical-constant(Str $name) {
        return self.global-package
          if $name eq 'GLOBAL';

        my @scopes := $!scopes;
        my int $i  := nqp::elems(@scopes);
        if $i > 1 {
            $i := $i - 1;
            while $i-- {
                my $found := nqp::atpos(@scopes,$i).find-lexical($name);
                if nqp::isconcrete($found) {
                    return nqp::istype($found,RakuAST::CompileTimeValue)
                      ?? $found
                      !! Nil;
                }
            }
        }

        my $found := self.resolve-lexical-constant-in-outer($name);
        return $found if nqp::isconcrete($found);

        my $setting := nqp::getattr(self,RakuAST::Resolver,'$!setting');
        nqp::isnull($setting) || !$setting
          ?? Nil
          !! self.IMPL-RESOLVE-LEXICAL-IN-SETTING($setting, $name)
    }

    # Resolves a name for an indirect lookup at BEGIN time. The innermost
    # declaration in the unit hides the context around it, and is found only
    # with a compile-time value. The context is asked when the unit has none.
    method IMPL-RESOLVE-BEGIN-TIME-CONSTANT(Str $name) {
        my @scopes := $!scopes;
        my int $i  := nqp::elems(@scopes);
        while $i-- {
            my $found := nqp::atpos(@scopes,$i).find-lexical($name);
            if nqp::isconcrete($found) {
                return nqp::istype($found,RakuAST::CompileTimeValue)
                  ?? $found
                  !! Nil;
            }
        }
        self.IMPL-BEGIN-TIME-CONSTANT-IN-OUTER($name)
    }

    # Resolves a name to the lexical declared in the compilation unit's
    # scopes, of any kind. The outer context is not consulted.
    method resolve-lexical-in-scopes(Str $name) {
        my @scopes := $!scopes;
        my int $i  := nqp::elems(@scopes);
        while $i-- {
            my $found := nqp::atpos(@scopes,$i).find-lexical($name);
            return $found if nqp::isconcrete($found);
        }
        Nil
    }

    # Resolves a name to the lexical constant declared in the
    # compilation unit's own scopes. The outer context and setting are
    # not consulted.
    method resolve-lexical-constant-in-scopes(Str $name) {
        if $name eq 'GLOBAL' {
            self.global-package
        }
        else {
            my @scopes := $!scopes;
            my int $i  := nqp::elems(@scopes);
            while $i-- {
                my $found := nqp::atpos(@scopes,$i).find-lexical($name);
                if nqp::isconcrete($found) {
                    return nqp::istype($found,RakuAST::CompileTimeValue)
                      ?? $found
                      !! Nil;
                }
            }
            Nil
        }
    }

    # Resolves a name to its lexical declaration if that declaration has a
    # compile-time value, otherwise Nil. A name bound to a non-constant
    # (e.g. `my \t := $runtime`) is not a compile-time constant, so the
    # innermost such binding yields Nil rather than an outer constant.
    method resolve-lexical-constant(Str $name, Bool :$current-scope-only) {

        # No need to look further
        if $name eq 'GLOBAL' {
            self.global-package
        }

        # If it's in the current scope only, just look at the top one, if any
        elsif $current-scope-only {
            my @scopes := $!scopes;
            my $found := nqp::elems(@scopes)
                ?? nqp::atpos(@scopes,-1).find-lexical($name)
                !! Nil;
            nqp::isconcrete($found)
              && nqp::istype($found,RakuAST::CompileTimeValue)
              ?? $found
              !! Nil
        }

        # Walk active scopes, most nested first.
        else {
            my @scopes := $!scopes;
            my int $i  := nqp::elems(@scopes);
            while $i-- {
                my $found := nqp::atpos(@scopes,$i).find-lexical($name);
                if nqp::isconcrete($found) {
                    return nqp::istype($found,RakuAST::CompileTimeValue)
                      ?? $found
                      !! Nil;
                }
            }

            # Fallback: same shape as resolve-lexical above. Try the captured
            # outer context; if that doesn't reach the setting (BEGIN-time
            # EVAL cases), walk $!setting directly. Needed here because
            # IMPL-FIXUP-DYNAMICALLY-COMPILED-BLOCK asks for constants via
            # this method when baking &routine / Nil / Mu etc. into
            # dynamically-compiled Code bodies.
            my $found := self.resolve-lexical-constant-in-outer($name);
            return $found if nqp::isconcrete($found);

            my $setting := nqp::getattr(self, RakuAST::Resolver, '$!setting');
            nqp::isnull($setting) || !$setting
              ?? Nil
              !! self.IMPL-RESOLVE-LEXICAL-IN-SETTING($setting, $name)
        }
    }
}

#-------------------------------------------------------------------------------
# The compiler resolver is used in the situation we are parsing code and
# building up a RakuAST as we go. We thus need to provide symbol resolutions
# for the sake of parse disambiguation, as well as to handle BEGIN-time code.
# A resolver may be created using an existing context, or it may be for a
# compilation unit whose outer scope is some version of the setting.
class RakuAST::Resolver::Compile
  is RakuAST::Resolver
{
    # Scopes stack; an array of RakuAST::Resolver::Compile::Scope.
    has Mu $!scopes;

    # The heredoc body being parsed, if any, as IMPL-ENTER-HEREDOC-BODY
    # records it.
    has Mu $!heredoc-body;

    # The names heredoc bodies used, each with the scopes opened later on
    # the heredoc's line that must not declare it after the body.
    has Mu $!heredoc-watches;

    # How many heredocs await their body, and what runs once they have it.
    has int $!heredocs-awaiting-body;
    has Mu $!after-heredoc-bodies;

    # Create a resolver from given arguments
    method new(
      Mu :$setting!,
      Mu :$outer!,
      Mu :$global!,
      Mu :$scopes,
      Mu :$attach-targets
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Resolver,'$!setting',$setting);
        nqp::bindattr($obj,RakuAST::Resolver,'$!outer',$outer);
        nqp::bindattr($obj,RakuAST::Resolver,'$!attach-targets',$attach-targets // nqp::hash());
        nqp::bindattr($obj,RakuAST::Resolver,'$!global',$global);
        nqp::bindattr($obj,RakuAST::Resolver,'$!packages',[]);
        nqp::bindattr($obj,RakuAST::Resolver,
          '$!our-package-decl-map', nqp::hash
        );
        nqp::bindattr($obj,RakuAST::Resolver,
          '$!compunit-role-groups',nqp::hash
        );
        nqp::bindattr($obj,RakuAST::Resolver,'$!exporthow',nqp::hash());
        nqp::bindattr($obj,RakuAST::Resolver,'$!sorries',[]);
        nqp::bindattr($obj,RakuAST::Resolver,'$!worries',[]);

        nqp::bindattr($obj,RakuAST::Resolver::Compile,'$!scopes',$scopes // []);
        $obj
    }

    # Create a resolver from a context and existing global. Used when we are
    # compiling a textual EVAL.
    method from-context(
                     Mu :$context!,
                     Mu :$global!,
      RakuAST::Resolver :$resolver
    ) {
        my $setting := $resolver
          ?? nqp::getattr($resolver,RakuAST::Resolver,'$!setting')
          !! self.IMPL-SETTING-FROM-CONTEXT($context);

        # The cloned scopes of an enclosing compilation are consulted
        # first, but lexicals living in an already-running caller frame
        # (like $/ and $!) are only reachable through the runtime context
        # chain, which also ends in the setting.
        my $obj := self.new(
          :$setting,
          :outer($context),
          :$global,
          :scopes(
             $resolver ?? nqp::clone($resolver.IMPL-SCOPES) !! Mu
          ),
          :attach-targets(
            $resolver ?? $resolver.IMPL-CLONE-ATTACH-TARGETS !! Mu
          ),
        );

        # The EVAL is in the package its context declares, and otherwise in
        # the package of the enclosing compilation, which a setting context
        # cannot name.
        if $resolver {
            nqp::bindattr($obj,RakuAST::Resolver,
              '$!enclosing-export-package',$resolver.export-package
            );

            my $package := $obj.resolve-lexical-constant-in-outer('$?PACKAGE');
            nqp::bindattr($obj,RakuAST::Resolver,'$!packages',$package
              ?? [RakuAST::Declaration::External::Package.new(
                    :lexical-name('$?PACKAGE'),
                    :compile-time-value($package.compile-time-value)
                 )]
              !! nqp::clone($resolver.IMPL-PACKAGES)
            );
        }
        $obj
    }

    method IMPL-SCOPES() { $!scopes }

    # An EVAL nested in a compilation running a begin-time effect walks out
    # of the frames of that compilation into the context the compilation is
    # compiled in. Only a nested EVAL binds what it finds there into its code.
    method IMPL-WALK-PAST-BEGIN-TIME() {
        my $state := nqp::getlexdyn('$*BEGIN-TIME-LOOKUP');

        unless nqp::isnull($state) {
            my $compiling := nqp::atpos($state,0);
            my @outers    := nqp::clone($compiling.IMPL-BEGIN-TIME-OUTERS);
            nqp::unshift(
              @outers,
              nqp::list(
                nqp::atpos($state,1),$compiling.outer-context
              )
            );
            nqp::bindattr(self,RakuAST::Resolver,'$!begin-time-outers',@outers);
        }
        Nil
    }

    method clone() {
        my $clone := nqp::findmethod(RakuAST::Resolver,'clone')(self);
        nqp::bindattr($clone,RakuAST::Resolver::Compile,
          '$!scopes',nqp::clone($!scopes)
        );
        $clone
    }

    method IMPL-PACKAGE-BODY-AROUND(Str $name) {
        self.IMPL-PACKAGE-BODY-AROUND-IN($!scopes, $name, 1)
    }

    # Create a resolver for a fresh compilation unit of the specified language
    # version.
    method from-setting(Str :$setting-name!) {
        my $setting := $setting-name eq 'NULL.c'
          ?? nqp::null
          !! nqp::gethllsym('Raku','ModuleLoader').load_setting($setting-name);

        # We can't actually have the global yet, since the resolver is
        # needed in order to look up the package meta-object used to
        # create it. Thus it's set later.
        self.new(:$setting, :outer($setting), :global(Mu))
    }

    method set-setting(Str :$setting-name!) {
        my $setting :=
          nqp::gethllsym('Raku','ModuleLoader').load_setting($setting-name);
        nqp::bindattr(self,RakuAST::Resolver,'$!setting',$setting);
        nqp::bindattr(self,RakuAST::Resolver,'$!outer',$setting);
    }

    # Pushes an active lexical scope to be considered in lookup. Used only in
    # batch resolve mode.
    method push-scope(RakuAST::LexicalScope $scope) {
        nqp::push(
          $!scopes,
          RakuAST::Resolver::Compile::Scope.new(:$scope, :batch-mode)
        );
        self.push-attach-target($scope)
          if nqp::istype($scope,RakuAST::AttachTarget);
        Nil
    }

    # Gets the current RakuAST::LexicalScope we are in during resolution.
    method current-scope() {
        nqp::atpos($!scopes,-1).scope
    }
    method outer-scope() {
        nqp::atpos($!scopes,nqp::elems($!scopes) - 2).scope
    }

    # Pops the top active lexical scope. Used only in batch resolve mode.
    method pop-scope() {
        my $scope := nqp::pop($!scopes);
        $scope.batch-mode
          || nqp::die('pop-scope should only be used on batch mode scopes');

        self.pop-attach-target($scope.scope)
          if nqp::istype($scope.scope,RakuAST::AttachTarget);
        Nil
    }

    # Enters a new scope. Used in compilation mode. In this case, declarations
    # are registered as they are made, so we don't have to have them immediately
    # linked into the tree.
    method enter-scope(RakuAST::LexicalScope $scope) {
        nqp::push($!scopes, RakuAST::Resolver::Compile::Scope.new(:$scope, :!batch-mode));
        if nqp::istype($scope, RakuAST::AttachTarget) {
            self.push-attach-target($scope);
        }
        Nil
    }

    method re-enter-scope(RakuAST::Resolver::Compile::Scope $scope) {
        nqp::push($!scopes, $scope);
        if nqp::istype($scope.scope, RakuAST::AttachTarget) {
            self.push-attach-target($scope.scope);
        }
        Nil
    }

    # Indicates that any implicit declarations for the current scope should now
    # come into force. Only used in compilation mode. Called by the compiler at
    # the appropriate point.
    method create-scope-implicits() {
        $!scopes[nqp::elems($!scopes) - 1].create-implicits();
        Nil
    }

    # Leaves a lexical scope. Used in compilation mode.
    method leave-scope() {
        my $scope := nqp::pop($!scopes);
        $scope.batch-mode &&
            nqp::die('leave-scope should never be used on batch mode scopes');
        if nqp::istype($scope.scope, RakuAST::AttachTarget) {
            self.pop-attach-target($scope.scope);
        }
        $scope
    }

    # Walks scopes from inner to outer and returns the first concrete value
    # returned from the evaluator.
    method find-scope-property(Code $evaluator) {
        # Walk active scopes, most nested first.
        my @scopes := $!scopes;
        my $res    := Nil;
        my int $i  := nqp::elems(@scopes);
        nqp::until(  # XXX do we really skip the outermost intentionally?
          $i-- == 0 || nqp::isconcrete(
            $res := $evaluator(nqp::atpos(@scopes,$i).scope)
          ),
          nqp::null
        );
        $res
    }

    # Whether the nearest active scope declaring the name is the outermost
    # one and declares it as the given declaration. A scope still being
    # parsed answers from its live declaration map, so its AST lexical
    # lookup table is not cached before its declarations are complete.
    # The outermost scope can be on the stack twice, entered by the parse
    # and pushed again by a batch walk, so scopes compare by node. A
    # routine's own scope finding the routine itself is skipped, since
    # that lookup runs in the enclosing frame.
    method IMPL-DECLARED-ONLY-IN-OUTERMOST-SCOPE(Str $name, Mu $decl) {
        my @scopes := $!scopes;
        my int $i := nqp::elems(@scopes);
        while $i-- {
            my $found := @scopes[$i].find-lexical($name);
            return nqp::eqaddr(@scopes[$i].scope, @scopes[0].scope) && nqp::eqaddr($found, $decl) ?? 1 !! 0
                if nqp::isconcrete($found)
                && !(nqp::eqaddr($found, $decl) && nqp::eqaddr(@scopes[$i].scope, $decl));
        }
        0
    }

    method IMPL-SCOPE-DEPTH() { nqp::elems($!scopes) }
    method IMPL-UNWIND-SCOPES(int $depth) {
        self.pop-scope() while nqp::elems($!scopes) > $depth;
        Nil
    }

    # The scopes, attachment targets and packages that code at this point
    # compiles in, as they stand now. A heredoc records them where it starts,
    # so its body binds names, attaches and declares as code there would.
    method IMPL-HEREDOC-STATE() {
        nqp::bindattr_i(self, RakuAST::Resolver::Compile, '$!heredocs-awaiting-body',
          $!heredocs-awaiting-body + 1);
        my @scopes;
        nqp::push(@scopes, $_.IMPL-SNAPSHOT) for $!scopes;
        nqp::hash(
          'scopes', @scopes,
          'attach-targets', self.IMPL-CLONE-ATTACH-TARGETS,
          'packages', nqp::clone(nqp::getattr(self, RakuAST::Resolver, '$!packages')))
    }

    # Switches to the state a heredoc recorded where it starts, for parsing
    # its body. The body notes the scopes where it is parsed, how many scopes
    # it runs in, and what IMPL-LEAVE-HEREDOC-BODY restores.
    method IMPL-ENTER-HEREDOC-BODY(Mu $state) {
        nqp::bindattr_i(self, RakuAST::Resolver::Compile, '$!heredocs-awaiting-body',
          $!heredocs-awaiting-body - 1);
        nqp::bindattr(self, RakuAST::Resolver::Compile, '$!heredoc-watches', nqp::hash())
          unless nqp::isconcrete($!heredoc-watches);
        my @scopes := $state<scopes>;
        $_.IMPL-TAKE-BODY-DECLARATIONS for @scopes;
        my int $shared;
        $shared++ while $shared < nqp::elems(@scopes) && $shared < nqp::elems($!scopes)
          && nqp::eqaddr(@scopes[$shared].scope, $!scopes[$shared].scope);
        nqp::bindattr(self, RakuAST::Resolver::Compile, '$!heredoc-body', nqp::hash(
          'outer', $!heredoc-body,
          'scopes', $!scopes,
          'parse-scopes', nqp::clone($!scopes),
          'depth', nqp::elems(@scopes),
          'shared', $shared,
          'attach-targets', nqp::getattr(self, RakuAST::Resolver, '$!attach-targets'),
          'packages', nqp::getattr(self, RakuAST::Resolver, '$!packages')));
        nqp::bindattr(self, RakuAST::Resolver::Compile, '$!scopes', @scopes);
        nqp::bindattr(self, RakuAST::Resolver, '$!attach-targets', $state<attach-targets>);
        nqp::bindattr(self, RakuAST::Resolver, '$!packages', $state<packages>);
        Nil
    }

    method IMPL-LEAVE-HEREDOC-BODY() {
        my %body := $!heredoc-body;
        nqp::bindattr(self, RakuAST::Resolver::Compile, '$!scopes', %body<scopes>);
        nqp::bindattr(self, RakuAST::Resolver, '$!attach-targets', %body<attach-targets>);
        nqp::bindattr(self, RakuAST::Resolver, '$!packages', %body<packages>);
        nqp::bindattr(self, RakuAST::Resolver::Compile, '$!heredoc-body', %body<outer>);
        Nil
    }

    method IMPL-HEREDOCS-AWAITING-BODY() { $!heredocs-awaiting-body }

    # Whether the heredoc body being parsed starts in the scope but is written
    # after its closing brace.
    method IMPL-HEREDOC-SCOPE-CLOSED(Mu $scope) {
        my $body := $!heredoc-body;
        return False unless nqp::isconcrete($body);
        my int $i := $body<depth>;
        my int $starts-in;
        while $i-- {
            $starts-in := 1 if nqp::eqaddr($!scopes[$i].scope, $scope);
        }
        return False unless $starts-in;
        for $body<parse-scopes> {
            return False if nqp::eqaddr($_.scope, $scope);
        }
        True
    }

    # Runs the code once the queued heredocs have their bodies.
    method IMPL-AFTER-HEREDOC-BODIES(Mu $code) {
        nqp::bindattr(self, RakuAST::Resolver::Compile, '$!after-heredoc-bodies', [])
          unless nqp::isconcrete($!after-heredoc-bodies);
        nqp::push($!after-heredoc-bodies, $code);
        Nil
    }

    # Called by the parser once it attached the queued heredoc bodies.
    method IMPL-HEREDOC-BODIES-ATTACHED() {
        my $after := $!after-heredoc-bodies;
        if nqp::isconcrete($after) && !$!heredocs-awaiting-body {
            nqp::bindattr(self, RakuAST::Resolver::Compile, '$!after-heredoc-bodies', Mu);
            $_() for $after;
        }
        Nil
    }

    # How code where the heredoc starts finds the name. Returns why the body
    # may not use it, or the empty string, and the declaration it finds. A
    # lookup notes why on the lookup node being parsed.
    method IMPL-HEREDOC-LOOKUP(Str $name, :$note) {
        my @scopes := $!scopes;
        my int $i := nqp::elems(@scopes);
        my $found := Nil;
        # The names the compiler declares for the code a body runs in are
        # exempt, such as self, the topic and those with a ? twigil.
        if $name eq 'self' || $name eq '$_' || $name eq '$/'
          || $name eq '$!' || $name eq '$¢'
          || nqp::eqat($name, '?', 1) || nqp::eqat($name, '::?', 0) {
            while $i-- {
                $found := @scopes[$i].find-lexical($name);
                return ['', $found] if nqp::isconcrete($found);
            }
            return ['', Nil];
        }
        my int $later;
        while $i-- {
            my $scope := @scopes[$i];
            $found := $scope.find-lexical($name);
            last if nqp::isconcrete($found);
            # A routine is visible in all of its scope, so one declared after
            # the heredoc starts is what code there calls. Anything else
            # declared then would be used before its declaration.
            $found := $scope.IMPL-FIND-LATER-LEXICAL($name);
            last if nqp::istype($found, RakuAST::Routine);
            $later := 1 if nqp::isconcrete($found);
            $found := Nil;
        }
        my str $refusal := self.IMPL-HEREDOC-REFUSAL($name, $i);
        if $later && $refusal eq '' {
            $refusal := $i >= 0 || nqp::isconcrete(self.resolve-lexical-in-outer($name))
              ?? 'ambiguous'
              !! 'undeclared';
        }
        # Where the body is written a package name not in scope is looked up
        # in the packages, which can reach the same package an our declared.
        elsif $refusal eq 'hidden' && nqp::istype($found, RakuAST::CompileTimeValue)
          && nqp::index('$@%&', nqp::substr($name, 0, 1)) < 0 {
            my $packages := nqp::getattr(self, RakuAST::Resolver, '$!packages');
            nqp::bindattr(self, RakuAST::Resolver, '$!packages', $!heredoc-body<packages>);
            my $in-packages := self.IMPL-RESOLVE-NAME-IN-PACKAGES(
              RakuAST::Name.from-identifier($name));
            nqp::bindattr(self, RakuAST::Resolver, '$!packages', $packages);
            if nqp::isconcrete($in-packages) {
                $refusal := nqp::eqaddr(nqp::decont($in-packages.compile-time-value),
                  nqp::decont($found.compile-time-value)) ?? '' !! 'ambiguous';
            }
        }
        if $refusal && $note {
            my $node := nqp::getlexdyn('$*IMPL-LOOKUP-NODE');
            $node.IMPL-HEREDOC-REFUSE($refusal, $name)
              if !nqp::isnull($node) && nqp::istype($node, RakuAST::Lookup);
        }
        [$refusal, $found]
    }

    # A body may only use a name meaning the same declaration where it starts,
    # in the scope at the index or none at -1, and where it is written. Hidden
    # is a name only in a block closed before the body.
    method IMPL-HEREDOC-REFUSAL(Str $name, int $found-at) {
        my $scopes := $!scopes;
        my $declaring := $found-at >= 0 ?? $scopes[$found-at].scope !! Mu;
        my $body := $!heredoc-body;
        my int $i := $found-at;
        while nqp::isconcrete($body) {
            return '' if $i >= $body<depth>
              || $i >= 0 && $scopes[$i].IMPL-DECLARED-THROUGH($name);
            my $start := $scopes;
            $scopes := $body<parse-scopes>;
            $i := nqp::elems($scopes);
            repeat { --$i } until $i < 0 || nqp::isconcrete($scopes[$i].find-lexical($name));
            if ($i >= 0 ?? !nqp::eqaddr($scopes[$i].scope, $declaring) !! nqp::isconcrete($declaring)) {
                return $i >= 0 && nqp::isconcrete($declaring)
                  || nqp::isconcrete(self.resolve-lexical-in-outer($name))
                  ?? 'ambiguous'
                  !! nqp::isconcrete($declaring) ?? 'hidden' !! 'undeclared';
            }
            self.IMPL-WATCH-LATER-SCOPES($name, $start, $scopes, $body<depth>, $i);
            $body := $body<outer>;
        }
        ''
    }

    # Notes the name on the scopes opened later on the heredoc's line that the
    # body is written in, and that do not declare it. One that declares it
    # after the body makes the body text mean another declaration.
    method IMPL-WATCH-LATER-SCOPES(Str $name, Mu $start, Mu $parse, int $depth, int $found-at) {
        my int $elems := nqp::elems($parse);
        my int $shared;
        while $shared < $depth && $shared < $elems
          && nqp::eqaddr($start[$shared].scope, $parse[$shared].scope) {
            ++$shared;
        }
        my int $i := $elems;
        while --$i > $found-at && $i >= $shared {
            my $scope := $parse[$i];
            $!heredoc-watches{nqp::objectid($scope) ~ ' ' ~ $name} := [$scope, $name];
        }
        Nil
    }

    # Reports a name a heredoc body used that a scope opened later on its line
    # declares after the body.
    method IMPL-CHECK-HEREDOC-WATCHES() {
        return Nil unless nqp::isconcrete($!heredoc-watches);
        for $!heredoc-watches {
            my $scope := $_.value[0];
            my $decl := $scope.find-lexical($_.value[1]);
            if nqp::isconcrete($decl) {
                my $ex := self.build-exception('X::Syntax::Heredoc::AmbiguousName',
                  :symbol($_.value[1]));
                (nqp::isconcrete($decl.origin) ?? $decl !! $scope.scope).IMPL-LOCATE-EXCEPTION($ex);
                self.add-sorry($ex);
            }
        }
        Nil
    }

    # Why the heredoc body being parsed may not use the name, or the empty
    # string when it may or no body is being parsed.
    method IMPL-HEREDOC-REFUSED(Str $name) {
        nqp::isconcrete($!heredoc-body) ?? self.IMPL-HEREDOC-LOOKUP($name)[0] !! ''
    }

    # Add a lexical declaration. Used when the compiler produces the
    # declaration, so that we can resolve it without requiring it to be
    # linked into the tree.
    method declare-lexical(RakuAST::Node $decl) {
        CATCH {
            if nqp::istype(nqp::getpayload($_), RakuAST::Exception::TooComplex) {
                self.build-exception('X::Syntax::Extension::TooComplex', name => nqp::getpayload($_).name).throw;
            }
            nqp::rethrow($_);
        }
        my int $top := nqp::elems($!scopes) - 1;
        my $body := $!heredoc-body;
        # A heredoc body written after a closing brace declares in the
        # innermost scope also open where it is written, which code where the
        # heredoc starts reaches by name too.
        if nqp::isconcrete($body) && $top == $body<depth> - 1 && $body<shared> < $body<depth>
          && nqp::istype($decl, RakuAST::Declaration) {
            $top := $body<shared> - 1;
            my $scope := $!scopes[$top].scope;
            $decl.set-hoisted-to($scope);
            $scope.add-generated-lexical-declaration($decl)
              if $decl.is-simple-lexical-declaration;
        }
        $!scopes[$top].declare-lexical($decl)
    }

    # Add a lexical declaration in the outer scope relative to the current one.
    # Used when the compiler produces the declaration, but already entered into
    # that declaration's inner scope.
    method declare-lexical-in-outer(RakuAST::Declaration $decl) {
        CATCH {
            if nqp::istype(nqp::getpayload($_), RakuAST::Exception::TooComplex) {
                self.build-exception('X::Syntax::Extension::TooComplex', name => nqp::getpayload($_).name).throw;
            }
            nqp::rethrow($_);
        }
        $!scopes[nqp::elems($!scopes) - 2].declare-lexical($decl)
    }

    # Resolves a lexical to its declaration. The declaration need not have a
    # compile-time value.
    method resolve-lexical(Str $name, Bool :$current-scope-only) {
        my @scopes := $!scopes;

        # If it's in the current scope only, we just look at the top one.
        if $current-scope-only {
            (my int $i := nqp::elems(@scopes))
              ?? @scopes[$i - 1].find-lexical($name)
              !! Nil
        }

        elsif $name eq 'GLOBAL' {
            self.global-package;
        }

        elsif nqp::isconcrete($!heredoc-body) {
            my @lookup := self.IMPL-HEREDOC-LOOKUP($name, :note);
            @lookup[0] ne ''
              ?? Nil
              !! nqp::isconcrete(nqp::atpos(@lookup,1))
                ?? nqp::atpos(@lookup,1)
                !! self.resolve-lexical-in-outer($name)
        }

        # Walk active scopes, most nested first.
        else {
            my int $i := nqp::elems(@scopes);
            my $found;

            nqp::until(
              nqp::not_i($i) || nqp::isconcrete(
                $found := @scopes[--$i].find-lexical($name)
              ),
              nqp::null
            );

            nqp::isconcrete($found)
              ?? $found
              !! self.resolve-lexical-in-outer($name)
        }
    }

    # Resolves a name to the lexical constant it refers to in the
    # enclosing scope, consulting only the compilation unit's own
    # scopes. The innermost scope is not searched and the outer
    # context is not consulted. This finds the declaration that a
    # same-named declaration in the current scope shadows.
    method resolve-shadowed-lexical-constant-in-scopes(Str $name) {
        if $name eq 'GLOBAL' {
            return self.global-package;
        }
        my @scopes := $!scopes;
        my int $i  := nqp::elems(@scopes);
        if $i > 1 {
            $i := $i - 1;
            while $i-- {
                my $found := @scopes[$i].find-lexical($name);
                if nqp::isconcrete($found) {
                    return nqp::istype($found, RakuAST::CompileTimeValue) ?? $found !! Nil;
                }
            }
        }
        Nil
    }

    # Resolves a name to the lexical constant it refers to in the
    # enclosing scope: the innermost scope is not searched. This finds
    # the declaration that a same-named declaration in the current
    # scope shadows. The fallback matches resolve-lexical-constant
    # below.
    method resolve-shadowed-lexical-constant(Str $name) {
        if $name eq 'GLOBAL' {
            return self.global-package;
        }
        my @scopes := $!scopes;
        my int $i  := nqp::elems(@scopes);
        if $i > 1 {
            $i := $i - 1;
            while $i-- {
                my $found := @scopes[$i].find-lexical($name);
                if nqp::isconcrete($found) {
                    return nqp::istype($found, RakuAST::CompileTimeValue) ?? $found !! Nil;
                }
            }
        }
        self.resolve-lexical-constant-in-outer($name)
    }

    # Resolves a name for an indirect lookup at BEGIN time. The innermost
    # declaration in the unit hides the context around it, and is found only
    # with a compile-time value. The context is asked when the unit has none.
    method IMPL-RESOLVE-BEGIN-TIME-CONSTANT(Str $name) {
        my @scopes := $!scopes;
        my int $i  := nqp::elems(@scopes);
        while $i-- {
            my $found := @scopes[$i].find-lexical($name);
            if nqp::isconcrete($found) {
                return nqp::istype($found, RakuAST::CompileTimeValue) ?? $found !! Nil;
            }
        }
        self.IMPL-BEGIN-TIME-CONSTANT-IN-OUTER($name)
    }

    # Resolves a name to the lexical declared in the compilation unit's
    # scopes, of any kind. The outer context is not consulted.
    method resolve-lexical-in-scopes(Str $name) {
        my @scopes := $!scopes;
        my int $i  := nqp::elems(@scopes);
        while $i-- {
            my $found := @scopes[$i].find-lexical($name);
            return $found if nqp::isconcrete($found);
        }
        Nil
    }

    # Resolves a name to the lexical constant declared in the
    # compilation unit's own scopes. The outer context is not
    # consulted.
    method resolve-lexical-constant-in-scopes(Str $name) {
        if $name eq 'GLOBAL' {
            return self.global-package;
        }
        my @scopes := $!scopes;
        my int $i  := nqp::elems(@scopes);
        while $i-- {
            my $found := @scopes[$i].find-lexical($name);
            if nqp::isconcrete($found) {
                return nqp::istype($found, RakuAST::CompileTimeValue) ?? $found !! Nil;
            }
        }
        Nil
    }

    # Resolves a name to its lexical declaration if that declaration has a
    # compile-time value, otherwise Nil. A name bound to a non-constant
    # (e.g. `my \t := $runtime`) is not a compile-time constant, so the
    # innermost such binding yields Nil rather than an outer constant.
    method resolve-lexical-constant(Str $name, Bool :$current-scope-only) {

        # Only one GLOBAL
        if $name eq 'GLOBAL' {
            self.global-package
        }

        # If it's in the current scope only, just look at the top one, if any
        elsif $current-scope-only {
            (my @scopes := $!scopes)
              && (my $found := @scopes[nqp::elems(@scopes) - 1].find-lexical($name))
              && nqp::isconcrete($found)
              && nqp::istype($found, RakuAST::CompileTimeValue)
              ?? $found
              !! Nil
        }

        elsif nqp::isconcrete($!heredoc-body) {
            my @lookup := self.IMPL-HEREDOC-LOOKUP($name, :note);
            my $found := @lookup[1];
            @lookup[0] ne '' ?? Nil
              !! nqp::isconcrete($found)
              ?? (nqp::istype($found, RakuAST::CompileTimeValue) ?? $found !! Nil)
              !! self.resolve-lexical-constant-in-outer($name)
        }

        # Walk active scopes, most nested first
        else {
            my @scopes := $!scopes;
            my int $i  := nqp::elems(@scopes);
            while $i-- {
                my $found := @scopes[$i].find-lexical($name);
                if nqp::isconcrete($found) {
                    return nqp::istype($found, RakuAST::CompileTimeValue)
                      ?? $found
                      !! Nil;
                }
            }

            # Fall back to looking in outer scopes
            self.resolve-lexical-constant-in-outer($name)
        }
    }

    method walk-scopes(Hash $seen, Code $inner-evaluator) {
        # Walk active scopes, most nested first.
        my @scopes := $!scopes;
        my int $i := nqp::elems(@scopes);
        while $i-- {
            my $scope := @scopes[$i];
            for $scope.lexical-declarations {
                my $name := $_.lexical-name;
                next if nqp::existskey($seen, $name)
                  || $scope.scope.IMPL-HIDES-META-NAME($name);
                $seen{$name} := 1;
                $inner-evaluator($name);
            }
            if nqp::istype($scope.scope, RakuAST::Package::Attachable) {
                for $scope.scope.attached-attributes {
                    my $name := $_.lexical-name;
                    next if nqp::existskey($seen, $name);
                    $seen{$name} := 1;
                    $inner-evaluator($name);
                }
            }
        }

        nqp::findmethod(RakuAST::Resolver, 'walk-scopes')(
          self, $seen, $inner-evaluator);
    }

}

#-------------------------------------------------------------------------------
# Information about a lexical scope that we are currently compiling.
class RakuAST::Resolver::Compile::Scope
  is RakuAST::Resolver
{
    # The scope.
    has RakuAST::LexicalScope $.scope;

    # If we are in batch mode. When we are, then we have a fully-formed tree
    # and can just look at it, assume it's immutable, etc. If not, then we
    # instead look at our live declaration map.
    has int $!batch-mode;

    # The live declaration map, used when not in batch mode.
    has Mu $!live-decl-map;

    # For a snapshot, the scope it was taken of, which declarations made
    # through the snapshot also reach.
    has Mu $!snapshot-of;

    # For a snapshot, the names heredoc bodies declared, which a body may use
    # though they are not visible where it is parsed.
    has Mu $!declared-through;

    # The declarations that heredoc bodies made through snapshots of this
    # scope, which a later heredoc body sees.
    has Mu $!declared-by-bodies;

    method new(RakuAST::LexicalScope :$scope!, int :$batch-mode) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Resolver::Compile::Scope,'$!scope',$scope);
        nqp::bindattr_i($obj,RakuAST::Resolver::Compile::Scope,
          '$!batch-mode',$batch-mode
        );
        nqp::bindattr($obj,RakuAST::Resolver::Compile::Scope,
          '$!live-decl-map',nqp::hash
        ) unless $batch-mode;
        $obj
    }

    method batch-mode() { $!batch-mode }

    # A copy of the scope holding only the declarations made so far. A scope
    # in batch mode is returned as it is.
    method IMPL-SNAPSHOT() {
        if $!batch-mode {
            self
        }
        else {
            my $snapshot := nqp::clone(self);
            nqp::bindattr($snapshot,RakuAST::Resolver::Compile::Scope,
              '$!live-decl-map',nqp::clone($!live-decl-map)
            );
            nqp::bindattr($snapshot,RakuAST::Resolver::Compile::Scope,
              '$!snapshot-of',self
            );
            nqp::bindattr($snapshot,RakuAST::Resolver::Compile::Scope,
              '$!declared-through',nqp::hash
            );
            nqp::bindattr($snapshot,RakuAST::Resolver::Compile::Scope,
              '$!declared-by-bodies',Mu
            );
            $snapshot
        }
    }

    # Declares on behalf of a heredoc body parsed in a snapshot of this scope.
    method IMPL-DECLARE-FROM-BODY(RakuAST::Node $decl) {
        my $existed := self.declare-lexical($decl);
        nqp::bindattr(self, RakuAST::Resolver::Compile::Scope,
          '$!declared-by-bodies', nqp::hash())
          unless nqp::isconcrete($!declared-by-bodies);
        nqp::bindkey($!declared-by-bodies,$decl.lexical-name,$decl);
        $existed
    }

    # Takes in what earlier heredoc bodies declared through snapshots of the
    # same scope, as a body that starts later on the line runs after them.
    method IMPL-TAKE-BODY-DECLARATIONS() {
        if nqp::isconcrete($!snapshot-of) {
            $!snapshot-of.IMPL-TAKE-BODY-DECLARATIONS;
            my $declared := nqp::getattr(
              $!snapshot-of,
              RakuAST::Resolver::Compile::Scope,
              '$!declared-by-bodies'
            );
            if nqp::isconcrete($declared) {
                for $declared {
                    my str $name := $_.key;
                    unless nqp::existskey($!live-decl-map,$name) {
                        nqp::bindkey($!live-decl-map,$name,$_.value);
                        nqp::bindkey($!declared-through,$name,0);
                    }
                }
            }
        }
        Nil
    }

    # For a snapshot, a declaration its scope made after the snapshot.
    method IMPL-FIND-LATER-LEXICAL(Str $name) {
        nqp::isconcrete($!snapshot-of)
          ?? $!snapshot-of.find-lexical($name)
          !! Nil
    }

    method IMPL-DECLARED-THROUGH(Str $name) {
        nqp::isconcrete($!declared-through)
          && nqp::existskey($!declared-through,$name)
    }

    method find-lexical(Str $name) {
        my $scope := $!scope;
        $!batch-mode
          ?? ($scope.find-lexical($name) // Nil)
          !! $scope.IMPL-HIDES-META-NAME($name)
            ??  Nil
            !! nqp::ifnull(
                 nqp::atkey($!live-decl-map,$name),
                 $scope.find-generated-lexical($name) // Nil
               )
    }

    method lexical-declarations() {
        my $declarations := $!scope.lexical-declarations;
        my @declarations := $!scope.IMPL-UNWRAP-LIST($declarations);
        unless $!batch-mode {
            for $!live-decl-map {
                nqp::push(@declarations,$_.value);
            }
        }
        @declarations
    }

    method declare-lexical(RakuAST::Node $decl) {
        nqp::die('Should not be calling declare-lexical in batch mode')
          if $!batch-mode;

        my str $name := $decl.lexical-name;
        my $existed  := nqp::atkey($!live-decl-map,$name);
        nqp::bindkey($!live-decl-map,$name,$decl);

        if nqp::isconcrete($!snapshot-of) {
            # The original scope may hold a declaration made after the snapshot.
            my $original := $!snapshot-of.IMPL-DECLARE-FROM-BODY($decl);
            $existed := $original if nqp::isnull($existed);
            nqp::bindkey($!declared-through,$name,0);
        }
        $existed
    }

    method create-implicits() {
        nqp::die('Should not be calling create-implicits in batch mode')
          if $!batch-mode;

        my $scope := $!scope;
        if nqp::istype($scope,RakuAST::ImplicitDeclarations) {
            for $scope.IMPL-UNWRAP-LIST($scope.get-implicit-declarations) {
                nqp::bindkey($!live-decl-map,$_.lexical-name,$_)
                  if $_.is-lexical;
            }
        }
        Nil
    }
}
