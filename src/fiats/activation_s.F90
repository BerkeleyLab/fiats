! Copyright (c) 2023-2025, The Regents of the University of California
! Terms of use are as specified in LICENSE.txt

#include "julienne-assert-macros.h"

submodule(activation_m) activation_s
  use julienne_m ,only : call_julienne_assert_, operator(.also.), operator(.isAtMost.)
  implicit none

  real            , parameter :: pi    = 3.141592653589793
  double precision, parameter :: pi_dp = 3.141592653589793D0

contains

    module procedure construct_from_component
      activation%selection_ = selection
    end procedure

    module procedure equals
      self_eq_rhs = self%selection_ == rhs%selection_
    end procedure

    module procedure function_name
      call_julienne_assert((lbound(activation_name,1) .isAtMost. self%selection_) .also. (self%selection_ .isAtMost. ubound(activation_name,1)))
      string = string_t(trim(activation_name(self%selection_)))
    end procedure

    module procedure construct_from_name
      select case(name)
        case("gelu")
          activation%selection_ = gelu
        case("identity")
          activation%selection_ = identity
        case("relu")
          activation%selection_ = relu
        case("sigmoid")
          activation%selection_ = sigmoid
        case("step")
          activation%selection_ = step
        case("swish")
          activation%selection_ = swish
        case("tanh")
          activation%selection_ = tanh_
        case default
          error stop "activation_s(construct_from_name): unknown name"
      end select
    end procedure

    module procedure default_real_evaluate
      select case(self%selection_)
        case(gelu)
          y = .5*x*(1. + erf(x/sqrt(2.)))
        case(identity)
          y = x
        case(relu) 
          y = max(0., x)
        case(sigmoid)
          y =  1./(1.+exp(-x))
        case(step)
          y = merge(1., 0., x>0.)
        case(swish)
          associate(sigmoid_activation => 1./(1.+exp(-x)))
            y = x*sigmoid_activation
          end associate
        case(tanh_)
          y = (exp(x) - exp(-x))/(exp(x) + exp(-x))
        case default
          error stop "activation_s(default_real_evaluate): unknown activation"
      end select
    end procedure

    module procedure double_precision_evaluate
      select case(self%selection_)
        case(gelu)
          y = .5D0*x*(1D0 + erf(x/sqrt(2D0)))
        case(identity)
          y = x
        case(relu) 
          y = max(0D0, x)
        case(sigmoid)
          y =  1D0/(1D0+exp(-x))
        case(step)
          y = merge(1D0, 0D0, x>0D0)
        case(swish)
          associate(sigmoid_activation => 1D0/(1D0+exp(-x)))
            y = x*sigmoid_activation
          end associate
        case(tanh_)
          y = (exp(x) - exp(-x))/(exp(x) + exp(-x))
        case default
          error stop "activation_s(double_precision_evaluate): unknown activation"
      end select
    end procedure
  
    module procedure default_real_differentiate
      select case(self%selection_)
        case(gelu)
          dy_dx = .5*(1. + erf(x/sqrt(2.))) + x*exp(-x**2/2.)/sqrt(2*pi)
        case(identity)
          dy_dx = 1.
        case(relu) 
          dy_dx = merge(1., 0., x>0.)
        case(sigmoid)
          dy_dx = exp(-x)/(1.+exp(-x))**2
        case(step)
          error stop "activation_s(default_real_differentiate): non-differentiable activation"
        case(swish)
          associate(sigmoid_activation => 1./(1.+exp(-x)), sigmoid_differentiate => exp(-x)/(1.+exp(-x))**2)
            dy_dx = sigmoid_activation + x * sigmoid_differentiate
          end associate
        case(tanh_)
          dy_dx = 1. - ((exp(x) - exp(-x))/(exp(x) + exp(-x)))**2
        case default
          error stop "activation_s(default_real_differentiate): unknown activation"
      end select
    end procedure

    module procedure double_precision_differentiate
      select case(self%selection_)
        case(gelu)
          dy_dx = .5D0*(1D0 + erf(x/sqrt(2D0))) + x*exp(-x**2/2D0)/sqrt(2D0*pi_dp)
        case(identity)
          dy_dx = 1D0
        case(relu) 
          dy_dx = merge(1D0, 0D0, x>0D0)
        case(sigmoid)
          dy_dx = exp(-x)/(1D0+exp(-x))**2
        case(step)
          error stop "activation_s(double_precision_differentiate): non-differentiable activation"
        case(swish)
          associate(sigmoid_activation => 1D0/(1D0+exp(-x)), sigmoid_differentiate => exp(-x)/(1D0+exp(-x))**2)
            dy_dx = sigmoid_activation + x * sigmoid_differentiate
          end associate
        case(tanh_)
          dy_dx = 1D0 - ((exp(x) - exp(-x))/(exp(x) + exp(-x)))**2
        case default
          error stop "activation_s(double_precision_differentiate): unknown activation"
      end select
    end procedure

end submodule activation_s
