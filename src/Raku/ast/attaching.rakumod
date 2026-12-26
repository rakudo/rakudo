# Done by any AST node that is the target for being attached to by another node.
# An attaching AST node is one that wants to be somehow attached to a parent
# element, because it has a semantic relationship with it. For example, a
# a (has-scoped) method will want to attach to the immediately enclosing
# package, while a placeholder parameter like $^a will want to attach to the
# nearest scope that can carry a signature. Attachment happens at parse time
# or BEGIN time.
role RakuAST::AttachTarget {
    # Returns a (possibly empty) List of attach target names for this node.
    method attach-target-names() { ... }
}

# Fake up an attach target for an existing package object
class RakuAST::Declaration::External::Package
  is RakuAST::Declaration::External::Constant
  does RakuAST::AttachTarget
{
    method attach-target-names() { ['package'] }

    method declarator() {
        my $how := self.compile-time-value.HOW;
        nqp::can($how,'declarator')
          ?? $how.declarator
          !! nqp::die("Unexpected HOW: " ~ $how.HOW.name($how));
    }

    method parsed-declarator() { self.declarator }
    method stubbed-meta-object() { self.compile-time-value }
    method meta-object() { self.compile-time-value }
    method can-have-attributes() { False }
    method attribute-type() { Attribute }

    method can-have-methods(--> Bool) {
        nqp::istype(self.compile-time-value.HOW,Metamodel::MethodContainer)
    }

    method ATTACH-METHOD(RakuAST::Methodish $method) {
        my str $method-name := nqp::istype($method,RakuAST::Method)
          && $method.private
          ?? "add_private_method"
          !! nqp::istype($method,RakuAST::Method)
               && $method.meta
            ?? "add_meta_method"
            !! $method.multiness eq 'multi'
              ?? "add_multi_method"
              !! "add_method";

        my $type := self.compile-time-value;
        $type.HOW."$method-name"(
          $type, $method.name.canonicalize, $method.meta-object
        );
    }
}
