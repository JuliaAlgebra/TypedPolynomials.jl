function _new_variable(name::Symbol, order)
    return :(Variable{$(esc(Expr(:quote, name))),$order}())
end
function _assign_new_variable(name::Symbol, order)
    return :($(esc(name)) = $(_new_variable(name, order)))
end

function _assign_new_variable(expr::Expr, order)
    if !@capture(expr, var_Symbol[indices__]) || isempty(indices)
        error("Expected an indexed variable such as x[1:2, 1:3]")
    end
    ranges = map(indices) do index
        if !@capture(index, lb_Int:ub_Int)
            error("Expected a range of literal integers in each dimension")
        end
        lb:ub
    end
    variables = [
        _new_variable(Symbol(var, "[", join(i, ","), "]"), order) for
        i in Iterators.product(ranges...)
    ]
    value = if length(ranges) == 1
        Expr(:tuple, variables...)
    else
        :(reshape(Variable[$(variables...)], $(size(variables)...)))
    end
    return :($(esc(var)) = $value)
end

_return_name(s::Symbol) = esc(s)
_return_name(expr::Expr) = esc(first(expr.args))

"""
Construct polynomial variables and bind them to local variables of the same
name. Usage:

Create a single variable named x:

    @polyvar(x)

Create several variables at the same time:

    @polyvar(x, y, z)

Create a tuple of variables x = (x1, x2, x3, x4):

    @polyvar(x[1:4])

Create an array with one literal integer range per dimension:

    @polyvar A[1:3, 1:3, 1:22]

For example, `A[2, 1, 22]` holds the variable named `A[2,1,22]`.
Array positions are one-based. The declared ranges supply the variable names.

Create variables x, y, a = (a1, a2, a3):

    @polyvar(x, y, a[1:3])

At global scope, declare every created binding constant with `constant = true`:

    @polyvar x y a[1:3] constant = true

`constant` must be a literal `true` or `false` and defaults to `false`.
A single declaration still returns its binding; multiple declarations return
a tuple of the bindings.

Choose the monomial ordering with `monomial_order`, it defaults to
`MP.Graded{MP.LexOrder}`:

    @polyvar x y monomial_order = MP.LexOrder

You can also assign the results of the macro to a tuple:

    vars = @polyvar(x[1:5])
    @assert typeof(vars[1]) == Variable{Symbol("x[1]"),MP.Graded{MP.LexOrder}}


"""
macro polyvar(args...)
    names = Any[]
    constant = false
    order = MP.Graded{MP.LexOrder}
    for arg in args
        if Base.Meta.isexpr(arg, :(=))
            if arg.args[1] == :constant
                constant = arg.args[2]
                constant isa Bool ||
                    error("Keyword argument `constant` must be a literal `true` or `false`")
            elseif arg.args[1] == :monomial_order
                order = esc(arg.args[2])
            else
                error("Unrecognized keyword argument `$(arg.args[1])`")
            end
        else
            push!(names, arg)
        end
    end
    assignments = [_assign_new_variable(name, order) for name in names]
    if constant
        assignments = [Expr(:const, expr) for expr in assignments]
    end
    result = if length(names) == 1
        _return_name(only(names))
    else
        Expr(:tuple, _return_name.(names)...)
    end
    return Expr(:block, assignments..., result)
end
