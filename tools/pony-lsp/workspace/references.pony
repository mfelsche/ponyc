use ".."
use "collections"
use "pony_compiler"

class val References
  """
  build index from definition to reference
  iterate the ast and for every reference thingy - resolve its definition
  and put it in a map from definition to reference
  """

  // we need to keep a reference to the module around
  // so we don't lose the main AST and thus have a bunch of dangling pointers
  let _module: Module
  let _channel: Channel
  let refs: Map[AST, Array[AST box]]

  new create(module: Module, channel: Channel) =>
    this._module = module
    this._channel = channel
    let visitor = _ReferencesVisitor
    module.ast.visit(visitor)
    this.refs = visitor.refs = Map[AST, Array[AST box]].create(0)

  fun find(definition: AST): Iterator[AST box] ref =>
    try
      refs(definition)?.values()
    else
      [].values()
    end

class ref _ReferencesVisitor is ASTVisitor
  var refs: Map[AST, Array[AST box]] = refs.create(64)

  new ref create() => None

  fun ref visit(ast: AST box): VisitResult =>
    match ast.id()
    // references to fields
    | TokenIds.tk_fletref() | TokenIds.tk_fvarref() | TokenIds.tk_embedref()
    // references to local variables
    | TokenIds.tk_letref() | TokenIds.tk_varref()
    // reference to parameter
    | TokenIds.tk_paramref()
    // reference to constructor
    | TokenIds.tk_newref() | TokenIds.tk_newberef()
    // reference to method/behaviour
    | TokenIds.tk_funref() | TokenIds.tk_beref()
    // tuple element reference
    | TokenIds.tk_tupleelemref()
    // reference to type/type-parameter
    | TokenIds.tk_typeref() | TokenIds.tk_typeparamref()
    // reference to package - point to the first module in the package
    | TokenIds.tk_packageref() =>
      let defs = ast.definitions()
      try
        let def = defs(0)?
        this.refs.upsert(
          def,
          [ast],
          {(current, provided) =>
            try
              // avoid adding the same reference multiple times
              // by ignoring references with the same position
              if not current.contains(
                provided(0)?,
                {(l, r) => l.position() == r.position() }) then
                current.append(provided)
              end
            end
            current
          }
        )
      end
    end
    Continue

  fun ref leave(ast: AST box): VisitResult =>
    Continue
