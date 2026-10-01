from logging import getLogger

from numpy import add, exp, float64, multiply, nan_to_num, power, vstack, where, zeros
from pandas import DataFrame

from pastas.typing import ArrayLike

from pastas.decorators import njit

logger = getLogger(__name__)


class RechargeBase:
    """Base class for classes that calculate the recharge."""

    _name = "RechargeBase"

    def __init__(self) -> None:
        self.snow = False
        self.nparam = 0

    def simulate(self, prec, evap, p, dt=1.0, return_full=False, **kwargs):
        pass

    def to_dict(self):
        """Method to export the recharge model object.

        Returns
        -------
        data: dict
            dictionary with all necessary information to reconstruct the StressModel
            object.
        """
        data = {
            "class": self._name,
        }
        return data
    
class TwoS(RechargeBase):
    """Recharge to the groundwater calculated based on
    :cite:t:`peterson_nonlinear_2014`.

    The water balance for the unsaturated zone reservoir is written as:

    .. math::
        \\frac{dS}{dt} = P_e - E_a - R

    where the fluxes $P_e$, $E_a$ and $R$ are calculated as:

    .. math::
        P_e = P \\left(1 - \\frac{S}{\\hat{S_{cap}}}\\right)^\\alpha

    .. math::
        E_a = E_p \\left(\\frac{S}{\\hat{S_{cap}}}\\right)^\\gamma

    .. math::
        R = \\hat{k_{sat}}\\left(\\frac{S}{\\hat{S_{cap}}}\\right)^{\\hat{\\beta}}

    with the parameters:

    .. math::
        \\hat{S_{cap}} = 10^{S_{cap}}; \\hat{k_{sat}} = 10^{k_{sat}}; \\hat{\\beta} =
        10^{\\beta}

    Note that the method currently uses forward Euler method to solve the ODE so
    significant water balance errors can occur.

    """

    _name = "TwoS"

    def __init__(self) -> None:
        RechargeBase.__init__(self)
        self.nparam = 9

    def get_init_parameters(self, name: str = "recharge") -> DataFrame:
        """Method to obtain the initial parameters.

        Parameters
        ----------
        name: str, optional
            String with the name that is used as prefix for the parameters.

        Returns
        -------
        parameters: pandas.DataFrame
            Pandas DataFrame with the parameters.
        """
        parameters = DataFrame(
            [
                (1.5, 0.5, 3.0, True, name, "uniform"),  # srmax
                (1.5, 0.5, 3.0, True, name, "uniform"),  # sdmax
                (1.0, 0.0, 1.5, True, name, "uniform"),  # alpha
                (1.0, 0.0, 3.0, True, name, "uniform"),  # ksr
                (1.0, 0.0, 3.0, True, name, "uniform"),  # ksd
                (0.5, 0.0, 1.5, True, name, "uniform"),  # betar
                (0.5, 0.0, 1.5, True, name, "uniform"),  # betad
                (1.0, 0.0, 2.0, True, name, "uniform"),  # gammar
                (1.0, 0.0, 2.0, True, name, "uniform"),  # gammad
            ],
            columns=["initial", "pmin", "pmax", "vary", "name", "dist"],
            index=[
                name + "_srmax",
                name + "_sdmax",
                name + "_alpha",
                name + "_ksr",
                name + "_ksd",
                name + "_betar",
                name + "_betad",
                name + "_gammar",
                name + "_gammad",
            ],
        )
        return parameters

    def simulate(
        self,
        prec: ArrayLike,
        evap: ArrayLike,
        p: ArrayLike,
        dt: float = 1.0,
        return_full: bool = False,
        **kwargs,
    ) -> ArrayLike | tuple[ArrayLike, ArrayLike, ArrayLike, ArrayLike]:
        """Simulate the recharge flux.

        Parameters
        ----------
        prec: array_like
            Precipitation flux in mm/d. Must have the same length as evap.
        evap: array_like
            Potential evapotranspiration flux in mm/d.
        p: array_like
            array_like object with the values as floats representing the model
            parameters.
        dt: float, optional
            time step for the calculation of the recharge.
        return_full: bool
            return all fluxes and states as NumPy arrays.

        Returns
        -------
        r: array_like or list of array_like
            Recharge flux calculated by the model is the argument full_output is
            False, otherwise a list with all fluxes and states.

        """
        rr, smr, ear, rd, smd, ead, pe = self.get_recharge(
            prec, evap, srmax=p[0], sdmax=p[1], alpha=p[2], ksr=p[3], ksd=p[4], 
            betar = p[5], betad = p[6], gammar = p[7], gammad = p[8], dt=dt
        )
        if return_full:
            return rr, smr, ear, rd, smd, ead, pe
        else:
            return nan_to_num(rd)

    @staticmethod
    @njit
    def get_recharge(
        prec: ArrayLike,
        evap: ArrayLike,
        srmax: float = 1.0,
        sdmax: float = 1.0,
        alpha: float = 1.0,
        ksr: float = 1.0,
        ksd: float = 1.0,
        betar: float = 0.5,
        betad: float = 0.5,
        gammar: float = 1.0,
        gammad: float = 1.0,
        dt: float = 1.0,
    ) -> tuple[ArrayLike, ArrayLike, ArrayLike, ArrayLike]:
        """Internal method used for the recharge calculation."""
        n = len(prec)
        # Create an empty arrays to store the fluxes and states
        pe = zeros(n, dtype=float64)  # Effective precipitation flux
        smr = zeros(n + 1, dtype=float64)  # Root zone storage state
        smd = zeros(n + 1, dtype=float64)
        rr = zeros(n, dtype=float64)  # Recharge flux
        rd = zeros(n, dtype=float64)
        ear = zeros(n, dtype=float64)  # Actual evaporation flux
        ead = zeros(n, dtype=float64)  # Actual evaporation flux
        # Update params
        srmax10 = power(10, srmax)
        sdmax10 = power(10, sdmax)
        ksr10 = power(10, ksr)
        ksd10 = power(10, ksd)
        betar10 = power(10, betar)
        betad10 = power(10, betad)
        # Set the initial system state
        smr[0] = srmax10 / 2
        smd[0] = sdmax10 / 2

        for t in range(n):
            smr_frac = smr[t] / srmax10
            pe[t] = prec[t] * power(1 - smr_frac, alpha)
            ear[t] = max(smr[t + 1], evap[t] * power(smr_frac, gammar))
            rr[t] = max(smr[t + 1], ksr10 * power(smr_frac, betar10))
            smr[t + 1] = min(srmax10, max(0.0, smr[t] + (pe[t] - ear[t] - rr[t]) * dt))
            
            smd_frac = smd[t] / sdmax10
            ead[t] = max(smd[t + 1], (evap[t] - ear[t]) * power(smd_frac, gammad))
            rd[t] = max(smd[t + 1], ksd10 * power(smd_frac, betad10))
            smd[t + 1] = min(sdmax10, max(0.0, smd[t] + (rr[t] - ead[t] - rd[t]) * dt))
        return rr, smr[1:], ear, rd, smd[1:], ead, pe

    def get_water_balance(
        self, prec: ArrayLike, evap: ArrayLike, p: ArrayLike, dt: float = 1.0, **kwargs
    ) -> DataFrame:
        rr, smr, ear, rd, smd, ead, pe = self.simulate(prec, evap, p=p, dt=dt, return_full=True, **kwargs)
        data = DataFrame(data=vstack((pe, smr, ear, rr, smd, ead, rd)).T, columns=["Pe", "Sr", "Ear", "Rr", "Sd", "Ead", "Rd"])
        return data
    
    
    
    
    